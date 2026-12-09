{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, when)
import Data.Char (isSpace)
import Data.Data (Data, cast, gmapQ)
import Data.Foldable (toList)
import Data.List (isSuffixOf, sortBy)
import Data.Ord (Down (..), comparing)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Ppr (showSDocUnsafe)
import GHC.Hs
import GHC.LanguageExtensions.Type qualified as Ext
import GHC.Parser qualified as Parser
import GHC.Parser.Header qualified as Header
import GHC.Parser.Lexer qualified as Lexer
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
import GHC.Utils.Error (emptyDiagOpts)
import GHC.Utils.Outputable (ppr)
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  )
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeFileName, (</>))
import System.IO (hClose, hPutStrLn, openTempFile, readFile', stderr)
import System.Process (readProcess)
import Text.Printf (printf)

data Metrics = Metrics
  { mDecisionPoints :: !Int
  , mNPath :: !Integer
  }
  deriving (Eq, Show)

data FnReport = FnReport
  { frFile :: !FilePath
  , frLine :: !Int
  , frName :: !String
  , frCC :: !Int
  , frNPath :: !Integer
  }
  deriving (Eq, Show)

data Config = Config
  { cfgMaxCC :: !Int
  , cfgMaxNPath :: !Integer
  , cfgShowAll :: !Bool
  , cfgTop :: !Int
  , cfgPaths :: ![FilePath]
  }

defaultConfig :: Config
defaultConfig =
  Config
    { cfgMaxCC = 10
    , cfgMaxNPath = 200
    , cfgShowAll = False
    , cfgTop = 0
    , cfgPaths = []
    }

parseArgs :: [String] -> Config -> Config
parseArgs [] cfg = cfg
parseArgs ("--max-cc" : n : rest) cfg = parseArgs rest cfg {cfgMaxCC = read n}
parseArgs ("--max-npath" : n : rest) cfg = parseArgs rest cfg {cfgMaxNPath = read n}
parseArgs ("--all" : rest) cfg = parseArgs rest cfg {cfgShowAll = True}
parseArgs ("--top" : n : rest) cfg = parseArgs rest cfg {cfgTop = read n}
parseArgs (p : rest) cfg = parseArgs rest cfg {cfgPaths = cfgPaths cfg ++ [p]}

unitM :: Metrics
unitM = Metrics 0 1

seqM :: Metrics -> Metrics -> Metrics
seqM (Metrics d1 n1) (Metrics d2 n2) = Metrics (d1 + d2) (n1 * n2)

seqAll :: [Metrics] -> Metrics
seqAll = foldr seqM unitM

baseExtensions :: EnumSet.EnumSet Ext.Extension
baseExtensions =
  EnumSet.fromList
    [ Ext.TraditionalRecordSyntax
    , Ext.BangPatterns
    , Ext.BinaryLiterals
    , Ext.ConstrainedClassMethods
    , Ext.ConstraintKinds
    , Ext.DeriveDataTypeable
    , Ext.DeriveFoldable
    , Ext.DeriveFunctor
    , Ext.DeriveGeneric
    , Ext.DeriveLift
    , Ext.DeriveTraversable
    , Ext.DoAndIfThenElse
    , Ext.EmptyCase
    , Ext.EmptyDataDecls
    , Ext.EmptyDataDeriving
    , Ext.ExistentialQuantification
    , Ext.ExplicitForAll
    , Ext.FieldSelectors
    , Ext.FlexibleContexts
    , Ext.FlexibleInstances
    , Ext.ForeignFunctionInterface
    , Ext.GADTSyntax
    , Ext.GeneralizedNewtypeDeriving
    , Ext.HexFloatLiterals
    , Ext.ImplicitPrelude
    , Ext.ImportQualifiedPost
    , Ext.InstanceSigs
    , Ext.KindSignatures
    , Ext.MonomorphismRestriction
    , Ext.MultiParamTypeClasses
    , Ext.NamedFieldPuns
    , Ext.NamedWildCards
    , Ext.NumericUnderscores
    , Ext.PatternGuards
    , Ext.PolyKinds
    , Ext.PostfixOperators
    , Ext.RankNTypes
    , Ext.RelaxedPolyRec
    , Ext.ScopedTypeVariables
    , Ext.StandaloneDeriving
    , Ext.StandaloneKindSignatures
    , Ext.StarIsType
    , Ext.TupleSections
    , Ext.TypeApplications
    , Ext.TypeOperators
    , Ext.TypeSynonymInstances
    , Ext.OverloadedStrings
    , Ext.GADTs
    , Ext.RecordWildCards
    , Ext.LambdaCase
    , Ext.MultiWayIf
    , Ext.ViewPatterns
    , Ext.DerivingStrategies
    , Ext.DeriveAnyClass
    , Ext.DataKinds
    , Ext.TypeFamilies
    , Ext.DefaultSignatures
    , Ext.FunctionalDependencies
    , Ext.UndecidableInstances
    , Ext.BlockArguments
    , Ext.DisambiguateRecordFields
    , Ext.DuplicateRecordFields
    , Ext.OverloadedRecordDot
    , Ext.PatternSynonyms
    , Ext.TypeAbstractions
    ]

extraExtensions :: String -> [Ext.Extension]
extraExtensions = \case
  "CPP" -> [Ext.Cpp]
  "MagicHash" -> [Ext.MagicHash]
  "UnboxedTuples" -> [Ext.UnboxedTuples]
  "TemplateHaskell" -> [Ext.TemplateHaskell, Ext.TemplateHaskellQuotes]
  "TemplateHaskellQuotes" -> [Ext.TemplateHaskellQuotes]
  "QuasiQuotes" -> [Ext.QuasiQuotes]
  "RecursiveDo" -> [Ext.RecursiveDo]
  "Arrows" -> [Ext.Arrows]
  "NegativeLiterals" -> [Ext.NegativeLiterals]
  "OverloadedLists" -> [Ext.OverloadedLists]
  "StrictData" -> [Ext.StrictData]
  "Strict" -> [Ext.Strict]
  "PackageImports" -> [Ext.PackageImports]
  "CApiFFI" -> [Ext.CApiFFI]
  "InterruptibleFFI" -> [Ext.InterruptibleFFI]
  "NondecreasingIndentation" -> [Ext.NondecreasingIndentation]
  "UnicodeSyntax" -> [Ext.UnicodeSyntax]
  "LexicalNegation" -> [Ext.LexicalNegation]
  "OrPatterns" -> [Ext.OrPatterns]
  _ -> []

parseExtensionPragmas :: String -> [Ext.Extension]
parseExtensionPragmas src =
  concat
    [ extraExtensions tok
    | blk <- pragmaBlocks (headerPrefix src)
    , "LANGUAGE" `elem` splitTokens blk
    , tok <- splitTokens blk
    ]
  where
    headerPrefix = go (0 :: Int)
      where
        go _ [] = []
        go 0 ('{' : '-' : '#' : rest) =
          let (blk, after) = takePragma rest
           in "{-#" ++ blk ++ "#-}" ++ go 0 after
        go depth ('{' : '-' : rest) = go (depth + 1) rest
        go depth ('-' : '}' : rest) | depth > 0 = go (depth - 1) rest
        go 0 ('-' : '-' : rest) = go 0 (dropWhile (/= '\n') rest)
        go 0 ('m' : 'o' : 'd' : 'u' : 'l' : 'e' : c : _) | isSpace c = []
        go 0 (c : rest) = c : go 0 rest
        go depth (_ : rest) = go depth rest

    takePragma [] = ([], [])
    takePragma ('#' : '-' : '}' : rest) = ([], rest)
    takePragma (c : rest) =
      let (blk, after) = takePragma rest
       in (c : blk, after)

    pragmaBlocks [] = []
    pragmaBlocks ('{' : '-' : '#' : rest) =
      let (blk, after) = takePragma rest
       in blk : pragmaBlocks after
    pragmaBlocks (_ : rest) = pragmaBlocks rest
    splitTokens = words . map (\c -> if c `elem` (",#-{}:" :: String) then ' ' else c)

mkOpts :: EnumSet.EnumSet Ext.Extension -> Lexer.ParserOpts
mkOpts exts = Lexer.mkParserOpts exts emptyDiagOpts [] False False False False

preprocessCpp :: FilePath -> IO String
preprocessCpp fp = do
  tmpDir <- getTemporaryDirectory
  bracket
    (openTempFile tmpDir ("hach-cpp-" ++ takeFileName fp ++ ".hspp"))
    (\(tmpPath, h) -> hClose h >> removeFile tmpPath)
    (\(tmpPath, h) -> do
      hClose h
      _ <- readProcess "ghc" ["-E", "-cpp", "-optP-P", "-o", tmpPath, fp] ""
      out <- readFile' tmpPath
      pure (unlines (filter (not . isLinePragma) (lines out)))
    )
  where
    isLinePragma l = "{-# LINE " `isPrefixOfStr` dropWhile isSpace l
    isPrefixOfStr [] _ = True
    isPrefixOfStr _ [] = False
    isPrefixOfStr (x : xs) (y : ys) = x == y && isPrefixOfStr xs ys

parseHaskellFile :: FilePath -> IO (Either String (HsModule GhcPs))
parseHaskellFile fp = do
  rawSrc <- readFile' fp
  let pragmaExts = parseExtensionPragmas rawSrc
      exts = foldr EnumSet.insert baseExtensions pragmaExts
  src <- if Ext.Cpp `elem` pragmaExts then preprocessCpp fp else pure rawSrc
  let buf = stringToStringBuffer src
      loc = mkRealSrcLoc (mkFastString fp) 1 1
      opts = mkOpts exts
      (_warns, _hdr) = Header.getOptions opts buf fp
      pstate = Lexer.initParserState opts buf loc
  case Lexer.unP Parser.parseModule pstate of
    Lexer.POk _ (L _ hsMod) -> pure (Right hsMod)
    Lexer.PFailed st ->
      let errLoc = psRealLoc (Lexer.loc st)
       in pure (Left (fp ++ ":" ++ show (srcLocLine errLoc) ++ ":" ++ show (srcLocCol errLoc) ++ ": parse error"))

spanLine :: SrcSpan -> Int
spanLine (RealSrcSpan r _) = srcSpanStartLine r
spanLine _ = 0

rdrNameStr :: RdrName -> String
rdrNameStr = occNameString . rdrNameOcc

exprName :: LHsExpr GhcPs -> Maybe String
exprName (L _ (HsVar _ (L _ r))) = Just (rdrNameStr r)
exprName (L _ (HsPar _ e)) = exprName e
exprName _ = Nothing

data FixityAssoc = AssocL | AssocR deriving (Eq, Show)

opFixity :: LHsExpr GhcPs -> (Int, FixityAssoc)
opFixity op = case exprName op of
  Just "$" -> (0, AssocR)
  Just "$!" -> (0, AssocR)
  Just ">>=" -> (1, AssocL)
  Just ">>" -> (1, AssocL)
  Just "=<<" -> (1, AssocR)
  Just "||" -> (2, AssocR)
  Just "&&" -> (3, AssocR)
  Just "<|>" -> (3, AssocL)
  Just "==" -> (4, AssocL)
  Just "/=" -> (4, AssocL)
  Just "<" -> (4, AssocL)
  Just "<=" -> (4, AssocL)
  Just ">" -> (4, AssocL)
  Just ">=" -> (4, AssocL)
  Just "elem" -> (4, AssocL)
  Just "notElem" -> (4, AssocL)
  Just "<$>" -> (4, AssocL)
  Just "<*" -> (4, AssocL)
  Just "*>" -> (4, AssocL)
  Just "<*>" -> (4, AssocL)
  Just ":" -> (5, AssocR)
  Just "++" -> (5, AssocR)
  Just "<>" -> (6, AssocR)
  Just "+" -> (6, AssocL)
  Just "-" -> (6, AssocL)
  Just "*" -> (7, AssocL)
  Just "/" -> (7, AssocL)
  Just "." -> (9, AssocR)
  Just "!!" -> (9, AssocL)
  _ -> (9, AssocL)

-- Reassociate GHC's pre-fixity left-associated OpApp chains using standard
-- Haskell precedences so `when ready $ write >> flush` binds `write >> flush`
-- inside the `$` argument rather than splitting `flush` outside `when`.
reassociateOps :: LHsExpr GhcPs -> LHsExpr GhcPs
reassociateOps e0@(L _ (OpApp {})) =
  let (firstTerm, pairs) = flattenOpChain e0
   in buildExpr firstTerm pairs
  where
    flattenOpChain (L _ (OpApp _ l op r)) =
      let (hd, rest) = flattenOpChain l
       in (hd, rest ++ [(op, r)])
    flattenOpChain other = (other, [])

    buildExpr lhs rest = fst (parsePrec 0 lhs rest)

    parsePrec minPrec lhs pairs = case pairs of
      [] -> (lhs, [])
      ((op, rhs) : more)
        | prec < minPrec -> (lhs, pairs)
        | otherwise ->
            let nextMin = if assoc == AssocR then prec else prec + 1
                (rhs', afterRhs) = parsePrec nextMin rhs more
                combined = noLocA (OpApp noExtField lhs op rhs')
             in parsePrec minPrec combined afterRhs
        where
          (prec, assoc) = opFixity op
reassociateOps other = other

isBoolOpName :: String -> Bool
isBoolOpName name = name == "&&" || name == "||"

data BranchComb = CombWhen | CombUnless | CombThreeWay deriving (Eq, Show)

isBranchCombinator :: LHsExpr GhcPs -> Maybe BranchComb
isBranchCombinator e = case exprName e of
  Just "when" -> Just CombWhen
  Just "unless" -> Just CombUnless
  Just "bool" -> Just CombThreeWay
  Just "maybe" -> Just CombThreeWay
  Just "either" -> Just CombThreeWay
  _ -> Nothing

isListBoolCombinator :: LHsExpr GhcPs -> Maybe String
isListBoolCombinator e = case exprName e of
  Just "and" -> Just "&&"
  Just "or" -> Just "||"
  _ -> Nothing

-- True if ANY binding or pattern anywhere in the module binds "otherwise"
-- (or imports a hiding/conflicting definition), so we never treat unqualified
-- "otherwise" as unconditional when it could be shadowed in any lexical scope.
hasShadowedOtherwise :: forall a. Data a => a -> Bool
hasShadowedOtherwise = go
  where
    go :: forall b. Data b => b -> Bool
    go x =
      let here =
            case (cast x :: Maybe (Pat GhcPs)) of
              Just (VarPat _ (L _ r)) -> rdrNameStr r == "otherwise"
              Just (AsPat _ (L _ r) _) -> rdrNameStr r == "otherwise"
              _ -> False
            || case (cast x :: Maybe (HsBind GhcPs)) of
              Just FunBind {fun_id = L _ r} -> rdrNameStr r == "otherwise"
              Just VarBind {var_id = r} -> rdrNameStr r == "otherwise"
              Just (PatSynBind _ (PSB {psb_id = L _ r})) -> rdrNameStr r == "otherwise"
              _ -> False
       in here || or (gmapQ go x)

isUnqualifiedOtherwise :: LHsExpr GhcPs -> Bool
isUnqualifiedOtherwise (L _ (HsVar _ (L _ (Unqual occ)))) = occNameString occ == "otherwise"
isUnqualifiedOtherwise (L _ (HsPar _ e)) = isUnqualifiedOtherwise e
isUnqualifiedOtherwise _ = False

isQualifiedPreludeOtherwise :: LHsExpr GhcPs -> Bool
isQualifiedPreludeOtherwise (L _ (HsVar _ (L _ (Qual modName occ)))) =
  showSDocUnsafe (ppr modName) == "Prelude" && occNameString occ == "otherwise"
isQualifiedPreludeOtherwise (L _ (HsPar _ e)) = isQualifiedPreludeOtherwise e
isQualifiedPreludeOtherwise _ = False

isOtherwiseGuard :: Bool -> [GuardLStmt GhcPs] -> Bool
isOtherwiseGuard otherwiseShadowed [L _ (BodyStmt _ e _ _)] =
  exprName e == Just "True"
    || isQualifiedPreludeOtherwise e
    || (not otherwiseShadowed && isUnqualifiedOtherwise e)
isOtherwiseGuard _ _ = False

collectApp :: LHsExpr GhcPs -> (LHsExpr GhcPs, [LHsExpr GhcPs])
collectApp = go []
  where
    go args (L _ (HsApp _ f x)) = go (x : args) f
    go args (L _ (HsAppType _ f _)) = go args f
    go args (L _ (HsPar _ e)) = go args e
    go args f = (f, args)

unwrapPar :: LHsExpr GhcPs -> LHsExpr GhcPs
unwrapPar (L _ (HsPar _ e)) = unwrapPar e
unwrapPar e = e

-- Compute (decision points, success paths, failure paths) for any pattern,
-- recursing compositionally through tuples, constructors, lists, and view
-- patterns so `(True, True)` has 2 distinct failure paths, while lazy `~pat`
-- performs no match-time constructor tests.
patOutcome :: Bool -> LPat GhcPs -> (Int, Integer, Integer)
patOutcome ow (L _ pat) = case pat of
  WildPat _ -> (0, 1, 0)
  VarPat _ _ -> (0, 1, 0)
  LazyPat _ p ->
    let m = lazyPatExprMetrics ow p
     in (mDecisionPoints m, mNPath m, 0)
  BangPat _ p -> patOutcome ow p
  ParPat _ p -> patOutcome ow p
  AsPat _ _ p -> patOutcome ow p
  SigPat _ p _ -> patOutcome ow p
  TuplePat _ ps _ -> matchPatsOutcome ow ps
  ListPat _ ps ->
    let (dp, sp, fp) = matchPatsOutcome ow ps
     in (1 + dp, sp, 1 + fp)
  ConPat {pat_args = details} ->
    let (dp, sp, fp) = matchPatsOutcome ow (conPatSubPats details)
     in (1 + dp, sp, 1 + fp)
  ViewPat _ e p ->
    let em = exprMetrics ow e
        (dp, sp, fp) = patOutcome ow p
     in (mDecisionPoints em + dp, mNPath em * sp, mNPath em * fp)
  LitPat {} -> (1, 1, 1)
  NPat {} -> (1, 1, 1)
  NPlusKPat {} -> (1, 1, 1)
  SumPat _ p _ _ ->
    let (dp, sp, fp) = patOutcome ow p
     in (1 + dp, sp, 1 + fp)
  SplicePat {} -> error "Unsupported SplicePat pattern splice in complexity checker"
  _ -> (0, 1, 0)

matchPatsOutcome :: Bool -> [LPat GhcPs] -> (Int, Integer, Integer)
matchPatsOutcome _ [] = (0, 1, 0)
matchPatsOutcome ow (p : ps) =
  let (dp1, s1, f1) = patOutcome ow p
      (dp2, s2, f2) = matchPatsOutcome ow ps
   in (dp1 + dp2, s1 * s2, f1 + s1 * f2)

patExprOnlyMetrics :: Bool -> LPat GhcPs -> Metrics
patExprOnlyMetrics ow p =
  let (dp, sp, fp) = patOutcome ow p
   in Metrics dp (sp + fp)

lazyPatExprMetrics :: Bool -> LPat GhcPs -> Metrics
lazyPatExprMetrics ow (L _ pat) = case pat of
  LazyPat _ p -> lazyPatExprMetrics ow p
  BangPat _ p -> lazyPatExprMetrics ow p
  ParPat _ p -> lazyPatExprMetrics ow p
  AsPat _ _ p -> lazyPatExprMetrics ow p
  SigPat _ p _ -> lazyPatExprMetrics ow p
  TuplePat _ ps _ -> seqAll (map (lazyPatExprMetrics ow) ps)
  ListPat _ ps -> seqAll (map (lazyPatExprMetrics ow) ps)
  ConPat {pat_args = details} -> seqAll (map (lazyPatExprMetrics ow) (conPatSubPats details))
  ViewPat _ e p -> seqM (exprMetrics ow e) (lazyPatExprMetrics ow p)
  SumPat _ p _ _ -> lazyPatExprMetrics ow p
  _ -> unitM

conPatSubPats :: HsConPatDetails GhcPs -> [LPat GhcPs]
conPatSubPats = \case
  PrefixCon _ ps -> ps
  InfixCon p1 p2 -> [p1, p2]
  RecCon (HsRecFields _ flds _) -> [hfbRHS fld | L _ fld <- flds, not (hfbPun fld)]

-- Compute (decision points, true-outcome paths, false-outcome paths) for an
-- expression used as a boolean condition. Tracks outcome-specific paths so
-- nested conditions like `if (if a then b else c) then 0 else 1` produce exact
-- acyclic path counts (4 per instance, 4^4 = 256 for 4 sequential instances).
condMetrics :: Bool -> LHsExpr GhcPs -> (Int, Integer, Integer)
condMetrics ow raw = case reassociateOps (unwrapPar raw) of
  L _ (OpApp _ l op r)
    | exprName op == Just "&&" ->
        let (dl, tl, fl) = condMetrics ow l
            (dr, tr, fr) = condMetrics ow r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
    | exprName op == Just "||" ->
        let (dl, tl, fl) = condMetrics ow l
            (dr, tr, fr) = condMetrics ow r
         in (1 + dl + dr, tl + fl * tr, fl * fr)
    | exprName op == Just "$" ->
        let (headFn, args) = collectApp l
         in condAppMetrics raw headFn (args ++ [r])
  L _ (HsIf _ c t e) ->
    let (dc, tc, fc) = condMetrics ow c
        (dt, tt, ft) = condMetrics ow t
        (de, te, fe) = condMetrics ow e
     in (1 + dc + dt + de, tc * tt + fc * te, tc * ft + fc * fe)
  L _ appExpr@(HsApp {}) ->
    let (headFn, args) = collectApp (noLocA appExpr)
     in condAppMetrics raw headFn args
  other -> genericCond other
  where
    condAppMetrics orig headFn args = case (exprName headFn, args) of
      (Just "not", [inner]) ->
        let (d, t, f) = condMetrics ow inner
         in (d, f, t)
      (Just "&&", [l, r]) ->
        let (dl, tl, fl) = condMetrics ow l
            (dr, tr, fr) = condMetrics ow r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
      (Just "||", [l, r]) ->
        let (dl, tl, fl) = condMetrics ow l
            (dr, tr, fr) = condMetrics ow r
         in (1 + dl + dr, tl + fl * tr, fl * fr)
      (Just "and", [arg]) ->
        case unwrapPar arg of
          L _ (ExplicitList _ es) -> foldAndCond es
          _ -> genericCond orig
      (Just "or", [arg]) ->
        case unwrapPar arg of
          L _ (ExplicitList _ es) -> foldOrCond es
          _ -> genericCond orig
      _ -> genericCond orig

    genericCond e =
      let m = exprMetrics ow e
       in (mDecisionPoints m, mNPath m, mNPath m)

    foldAndCond [] = (0, 1, 0)
    foldAndCond [e] = condMetrics ow e
    foldAndCond (e : es) =
      let (d1, t1, f1) = condMetrics ow e
          (d2, t2, f2) = foldAndCond es
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)

    foldOrCond [] = (0, 0, 1)
    foldOrCond [e] = condMetrics ow e
    foldOrCond (e : es) =
      let (d1, t1, f1) = condMetrics ow e
          (d2, t2, f2) = foldOrCond es
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

evalAndOrList :: Bool -> String -> [LHsExpr GhcPs] -> Metrics
evalAndOrList _ _ [] = unitM
evalAndOrList ow _ [e] = exprMetrics ow e
evalAndOrList ow opName es =
  let (d, t, f) = case opName of
        "&&" -> foldAnd es
        _ -> foldOr es
   in Metrics d (t + f)
  where
    foldAnd [] = (0, 1, 0)
    foldAnd [x] = condMetrics ow x
    foldAnd (x : xs) =
      let (d1, t1, f1) = condMetrics ow x
          (d2, t2, f2) = foldAnd xs
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)
    foldOr [] = (0, 0, 1)
    foldOr [x] = condMetrics ow x
    foldOr (x : xs) =
      let (d1, t1, f1) = condMetrics ow x
          (d2, t2, f2) = foldOr xs
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

scoreWhen :: Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreWhen ow cond body =
  let (dc, tc, fc) = condMetrics ow cond
      mb = exprMetrics ow body
   in Metrics (1 + dc + mDecisionPoints mb) (tc * mNPath mb + fc)

scoreUnless :: Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreUnless ow cond body =
  let (dc, tc, fc) = condMetrics ow cond
      mb = exprMetrics ow body
   in Metrics (1 + dc + mDecisionPoints mb) (fc * mNPath mb + tc)

scoreThreeWayCombinator :: Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreThreeWayCombinator ow b1 b2 scrut =
  let m1 = exprMetrics ow b1
      m2 = exprMetrics ow b2
      ms = exprMetrics ow scrut
   in Metrics
        (1 + mDecisionPoints ms + mDecisionPoints m1 + mDecisionPoints m2)
        (mNPath ms * (mNPath m1 + mNPath m2))

scoreCall :: Bool -> LHsExpr GhcPs -> [LHsExpr GhcPs] -> Metrics
scoreCall ow headFn args = case (exprName headFn, args) of
  (Just opName, [l, r])
    | isBoolOpName opName ->
        let (dc, tc, fc) = condMetrics ow (noLocA (OpApp noExtField l headFn r))
         in Metrics dc (tc + fc)
  _ -> case (isListBoolCombinator headFn, args) of
    (Just opName, [arg]) ->
      case unwrapPar arg of
        L _ (ExplicitList _ es) -> evalAndOrList ow opName es
        _ -> seqAll [exprMetrics ow headFn, exprMetrics ow arg]
    _ -> case (isBranchCombinator headFn, args) of
      (Just CombWhen, cond : body : rest) ->
        seqAll (scoreWhen ow cond body : map (exprMetrics ow) rest)
      (Just CombUnless, cond : body : rest) ->
        seqAll (scoreUnless ow cond body : map (exprMetrics ow) rest)
      (Just CombThreeWay, b1 : b2 : scrut : rest) ->
        seqAll (scoreThreeWayCombinator ow b1 b2 scrut : map (exprMetrics ow) rest)
      _ -> seqAll (exprMetrics ow headFn : map (exprMetrics ow) args)

exprMetrics :: Bool -> LHsExpr GhcPs -> Metrics
exprMetrics ow raw = case reassociateOps raw of
  L _ expr -> case expr of
    HsVar {} -> unitM
    HsUnboundVar {} -> unitM
    HsOverLabel {} -> unitM
    HsIPVar {} -> unitM
    HsOverLit {} -> unitM
    HsLit {} -> unitM
    HsLam _ _ mg -> matchGroupMetrics ow mg
    HsApp {} ->
      let (headFn, args) = collectApp (noLocA expr)
       in scoreCall ow headFn args
    HsAppType _ e _ -> exprMetrics ow e
    OpApp _ l op r
      | maybe False isBoolOpName (exprName op) ->
          let (dc, tc, fc) = condMetrics ow (noLocA expr)
           in Metrics dc (tc + fc)
      | exprName op == Just "$" ->
          let (headFn, args) = collectApp l
           in scoreCall ow headFn (args ++ [r])
      | otherwise -> seqAll [exprMetrics ow l, exprMetrics ow op, exprMetrics ow r]
    NegApp _ e _ -> exprMetrics ow e
    HsPar _ e -> exprMetrics ow e
    SectionL _ l op -> seqM (exprMetrics ow l) (exprMetrics ow op)
    SectionR _ op r -> seqM (exprMetrics ow op) (exprMetrics ow r)
    ExplicitTuple _ args _ ->
      seqAll [exprMetrics ow e | Present _ e <- args]
    ExplicitSum _ _ _ e -> exprMetrics ow e
    HsCase _ scrut mg ->
      seqM (exprMetrics ow scrut) (matchGroupMetrics ow mg)
    HsIf _ c t e ->
      let (dc, tc, fc) = condMetrics ow c
          mt = exprMetrics ow t
          me = exprMetrics ow e
       in Metrics
            (1 + dc + mDecisionPoints mt + mDecisionPoints me)
            (tc * mNPath mt + fc * mNPath me)
    HsMultiIf _ grhss -> grhsListMetrics ow grhss
    HsLet _ lbs body -> seqM (localValueBindsMetrics ow lbs) (exprMetrics ow body)
    HsDo _ flavour (L _ stmts) -> doStmtsMetrics ow flavour stmts
    ExplicitList _ es -> seqAll (map (exprMetrics ow) es)
    RecordCon _ _ flds -> recFieldsMetrics ow flds
    RecordUpd _ e flds -> seqM (exprMetrics ow e) (recUpdFieldsMetrics ow flds)
    HsGetField _ e _ -> exprMetrics ow e
    HsProjection {} -> unitM
    ExprWithTySig _ e _ -> exprMetrics ow e
    ArithSeq _ _ info -> case info of
      From e -> exprMetrics ow e
      FromThen e1 e2 -> seqM (exprMetrics ow e1) (exprMetrics ow e2)
      FromTo e1 e2 -> seqM (exprMetrics ow e1) (exprMetrics ow e2)
      FromThenTo e1 e2 e3 -> seqAll [exprMetrics ow e1, exprMetrics ow e2, exprMetrics ow e3]
    HsTypedBracket _ e -> exprMetrics ow e
    HsUntypedBracket {} -> unitM
    HsTypedSplice {} -> error "Unsupported HsTypedSplice in complexity checker"
    HsUntypedSplice {} -> error "Unsupported HsUntypedSplice in complexity checker"
    HsProc {} -> error "Unsupported HsProc arrow syntax in complexity checker"
    HsStatic _ e -> exprMetrics ow e
    HsPragE _ _ e -> exprMetrics ow e
    HsEmbTy {} -> unitM
    HsForAll {} -> unitM
    HsQual {} -> unitM
    HsFunArr {} -> unitM

recFieldsMetrics :: Bool -> HsRecordBinds GhcPs -> Metrics
recFieldsMetrics ow (HsRecFields _ flds _) =
  seqAll [exprMetrics ow (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

recUpdFieldsMetrics :: Bool -> LHsRecUpdFields GhcPs -> Metrics
recUpdFieldsMetrics ow = \case
  RegularRecUpdFields _ flds ->
    seqAll [exprMetrics ow (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]
  OverloadedRecUpdFields _ flds ->
    seqAll [exprMetrics ow (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

-- In a do-block or comprehension, refutable BindStmt patterns (`Just x <- act`)
-- introduce a branch (match success vs failure) and comprehension BodyStmt
-- filters introduce a guard decision.
doStmtsMetrics :: Bool -> HsDoFlavour -> [ExprLStmt GhcPs] -> Metrics
doStmtsMetrics ow flavour = go
  where
    isComp = case flavour of
      ListComp -> True
      MonadComp -> True
      _ -> False

    go [] = unitM
    go (L _ stmt : rest) = case stmt of
      LastStmt _ e _ _ -> seqM (exprMetrics ow e) (go rest)
      BindStmt _ pat e ->
        let me = exprMetrics ow e
            (pdp, psp, pfp) = patOutcome ow pat
            restM = go rest
         in Metrics
              (mDecisionPoints me + pdp + mDecisionPoints restM)
              (mNPath me * (psp * mNPath restM + pfp))
      BodyStmt _ e _ _
        | isComp ->
            let (dc, tc, fc) = condMetrics ow e
                restM = go rest
             in Metrics
                  (1 + dc + mDecisionPoints restM)
                  (tc * mNPath restM + fc)
        | otherwise -> seqM (exprMetrics ow e) (go rest)
      LetStmt _ lbs -> seqM (localValueBindsMetrics ow lbs) (go rest)
      ParStmt _ blocks _ _ ->
        let bm = seqAll [go ss | ParStmtBlock _ ss _ _ <- blocks]
         in seqM bm (go rest)
      TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
        let tm = seqAll ([go ss, exprMetrics ow u] ++ maybe [] ((: []) . exprMetrics ow) mb)
         in seqM tm (go rest)
      RecStmt {recS_stmts = L _ ss} -> seqM (go ss) (go rest)

-- Evaluate a comma-separated sequence of guard statements within one GRHS.
-- Returns (decision points from tests, paths that pass all guards, paths that
-- fail one of the guards and fall through to the next branch).
guardSeqOutcome :: Bool -> [GuardLStmt GhcPs] -> (Int, Integer, Integer)
guardSeqOutcome _ [] = (0, 1, 0)
guardSeqOutcome ow guards = go guards
  where
    go [] = (0, 1, 0)
    go (s@(L _ stmt) : rest) = case stmt of
      BodyStmt _ e _ _
        | isOtherwiseGuard ow [s] -> go rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics ow e
                (dr, tr, fr) = go rest
             in (1 + dc + dr, tc * tr, fc + tc * fr)
      BindStmt _ pat e ->
        let me = exprMetrics ow e
            (pdp, psp, pfp) = patOutcome ow pat
            (dr, tr, fr) = go rest
         in ( mDecisionPoints me + pdp + dr
            , mNPath me * psp * tr
            , mNPath me * (pfp + psp * fr)
            )
      LetStmt _ lbs ->
        let lm = localValueBindsMetrics ow lbs
            (dr, tr, fr) = go rest
         in (mDecisionPoints lm + dr, mNPath lm * tr, mNPath lm * fr)
      LastStmt _ e _ _
        | isOtherwiseGuard ow [s] -> go rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics ow e
                (dr, tr, fr) = go rest
             in (1 + dc + dr, tc * tr, fc + tc * fr)
      _ -> go rest

-- Evaluate a chain of guarded RHS branches sequentially, returning both the
-- accepted-branch metrics and the number of guard-failure paths that fall
-- through to a subsequent equation.
grhsListOutcome :: Bool -> [LGRHS GhcPs (LHsExpr GhcPs)] -> (Metrics, Integer)
grhsListOutcome ow = go
  where
    go [] = (Metrics 0 0, 1)
    go (L _ (GRHS _ guards body) : rest)
      | null guards || isOtherwiseGuard ow guards = (exprMetrics ow body, 0)
      | otherwise =
          let (dg, tg, fg) = guardSeqOutcome ow guards
              mb = exprMetrics ow body
              (mr, fall) = go rest
           in ( Metrics
                  (dg + mDecisionPoints mb + mDecisionPoints mr)
                  (tg * mNPath mb + fg * mNPath mr)
              , fg * fall
              )

grhsListMetrics :: Bool -> [LGRHS GhcPs (LHsExpr GhcPs)] -> Metrics
grhsListMetrics ow grhss =
  let (m, fall) = grhsListOutcome ow grhss
   in m {mNPath = mNPath m + fall}

grhssOutcome :: Bool -> GRHSs GhcPs (LHsExpr GhcPs) -> (Metrics, Integer)
grhssOutcome ow (GRHSs _ grhss lbs) =
  let (gm, fall) = grhsListOutcome ow grhss
      lm = localValueBindsMetrics ow lbs
   in (seqM gm lm, fall * mNPath lm)

grhssMetrics :: Bool -> GRHSs GhcPs (LHsExpr GhcPs) -> Metrics
grhssMetrics ow (GRHSs _ grhss lbs) =
  seqM (grhsListMetrics ow grhss) (localValueBindsMetrics ow lbs)

matchGroupMetrics :: Bool -> MatchGroup GhcPs (LHsExpr GhcPs) -> Metrics
matchGroupMetrics ow (MG _ (L _ matches)) = go matches
  where
    go [] = unitM
    go [L _ m] =
      let pats = unLoc (m_pats m)
          pm = patExprOnlyMetricsList pats
       in seqM pm (grhssMetrics ow (m_grhss m))
    go (L _ m : rest) =
      let pats = unLoc (m_pats m)
          (patDp, patSucc, patFail) = matchPatsOutcome ow pats
          (gm, guardFall) = grhssOutcome ow (m_grhss m)
          mr = go rest
          fallPaths = patFail + patSucc * guardFall
          successPaths = patSucc * mNPath gm
          dp = patDp + mDecisionPoints gm + mDecisionPoints mr
          np = successPaths + fallPaths * mNPath mr
       in if fallPaths == 0
            then Metrics (patDp + mDecisionPoints gm) successPaths
            else Metrics dp np
    patExprOnlyMetricsList ps =
      let (dp, sp, fp) = matchPatsOutcome ow ps
       in Metrics (if fp > 0 then max 0 (dp - countTopRefut ps) else dp) (max 1 sp)
    countTopRefut = length . filter (\p -> let (_, _, f) = patOutcome ow p in f > 0)

-- Fold local 0-arg value bindings into their enclosing function, while local
-- functions that take parameters are reported as their own functions so every
-- function is audited without multiplying unrelated local helpers together.
isParameterizedFunBind :: HsBind GhcPs -> Bool
isParameterizedFunBind FunBind {fun_matches = MG _ (L _ (L _ m : _))} =
  not (null (unLoc (m_pats m)))
isParameterizedFunBind _ = False

localValueBindsMetrics :: Bool -> HsLocalBinds GhcPs -> Metrics
localValueBindsMetrics ow = \case
  HsValBinds _ (ValBinds _ binds _) ->
    seqAll [bindMetrics ow b | L _ b <- toList binds, not (isParameterizedFunBind b)]
  HsValBinds _ (XValBindsLR _) -> unitM
  HsIPBinds _ (IPBinds _ bs) -> seqAll [exprMetrics ow e | L _ (IPBind _ _ e) <- bs]
  EmptyLocalBinds _ -> unitM

bindMetrics :: Bool -> HsBind GhcPs -> Metrics
bindMetrics ow = \case
  FunBind {fun_matches = mg} -> matchGroupMetrics ow mg
  PatBind {pat_lhs = p, pat_rhs = rhs} -> seqM (patExprOnlyMetrics ow p) (grhssMetrics ow rhs)
  VarBind {var_rhs = rhs} -> exprMetrics ow rhs
  PatSynBind _ (PSB {psb_def = defPat, psb_dir = ExplicitBidirectional mg}) ->
    seqM (patExprOnlyMetrics ow defPat) (matchGroupMetrics ow mg)
  PatSynBind _ (PSB {psb_def = defPat}) -> patExprOnlyMetrics ow defPat

-- Generic reachability-independent check over the full parsed AST: any splice
-- (declaration, pattern, expression, or type) or arrow proc anywhere in the
-- module fails the audit visibly.
findUnsupportedSyntax :: forall a. Data a => FilePath -> a -> [String]
findUnsupportedSyntax fp = go
  where
    go :: forall b. Data b => b -> [String]
    go x =
      let here =
            case (cast x :: Maybe (HsDecl GhcPs)) of
              Just (SpliceD {}) -> [fp ++ ": unsupported SpliceD declaration splice"]
              _ -> []
            ++ case (cast x :: Maybe (Pat GhcPs)) of
              Just (SplicePat {}) -> [fp ++ ": unsupported SplicePat pattern splice"]
              _ -> []
            ++ case (cast x :: Maybe (HsExpr GhcPs)) of
              Just (HsTypedSplice {}) -> [fp ++ ": unsupported HsTypedSplice expression splice"]
              Just (HsUntypedSplice {}) -> [fp ++ ": unsupported HsUntypedSplice expression splice"]
              Just (HsProc {}) -> [fp ++ ": unsupported HsProc arrow syntax"]
              _ -> []
            ++ case (cast x :: Maybe (HsType GhcPs)) of
              Just (HsSpliceTy {}) -> [fp ++ ": unsupported HsSpliceTy type splice"]
              _ -> []
            ++ case (cast x :: Maybe (HsUntypedSplice GhcPs)) of
              Just _ -> [fp ++ ": unsupported HsUntypedSplice syntax"]
              _ -> []
       in here ++ concat (gmapQ go x)

-- Generic collector over the full AST subtree so parameterized local helpers
-- inside expressions, do-binds, guards, local PatBinds, pattern synonyms, or
-- view patterns can never escape reporting.
collectLocalReports :: forall a. Data a => FilePath -> String -> Bool -> a -> [FnReport]
collectLocalReports fp prefix ow = go
  where
    go :: forall b. Data b => b -> [FnReport]
    go x = case (cast x :: Maybe (LHsBind GhcPs)) of
      Just lb@(L _ bind)
        | isParameterizedFunBind bind -> extractBindReports fp prefix ow lb
      _ -> concat (gmapQ go x)

patName :: LPat GhcPs -> String
patName (L _ (VarPat _ (L _ r))) = rdrNameStr r
patName (L _ (ParPat _ p)) = patName p
patName p = trim (showSDocUnsafe (ppr p))
  where
    trim = unwords . words . map (\c -> if isSpace c then ' ' else c)

extractBindReports :: FilePath -> String -> Bool -> LHsBind GhcPs -> [FnReport]
extractBindReports fp prefix ow (L loc bind) = case bind of
  FunBind {fun_id = L _ r, fun_matches = mg} ->
    let m = matchGroupMetrics ow mg
        nm = if null prefix then rdrNameStr r else prefix ++ "." ++ rdrNameStr r
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm ow mg
  PatBind {pat_lhs = pat, pat_rhs = rhs} ->
    let m = seqM (patExprOnlyMetrics ow pat) (grhssMetrics ow rhs)
        nm = if null prefix then patName pat else prefix ++ "." ++ patName pat
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm ow pat ++ collectLocalReports fp nm ow rhs
  PatSynBind _ (PSB {psb_id = L _ r, psb_def = defPat, psb_dir = dir}) ->
    let nm = "pattern(" ++ rdrNameStr r ++ ")"
        defLocals = collectLocalReports fp nm ow defPat
        builderReports = case dir of
          ExplicitBidirectional mg ->
            let m = matchGroupMetrics ow mg
             in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
                  : collectLocalReports fp nm ow mg
          _ -> []
     in builderReports ++ defLocals
  _ -> []

extractDeclReports :: FilePath -> Bool -> LHsDecl GhcPs -> [FnReport]
extractDeclReports fp ow (L loc decl) = case decl of
  ValD _ b -> extractBindReports fp "" ow (L loc b)
  TyClD _ ClassDecl {tcdLName = L _ clsName, tcdMeths = meths} ->
    let clsLabel = "class(" ++ rdrNameStr clsName ++ ")"
     in concat [extractBindReports fp clsLabel ow b | b <- toList meths]
  InstD _ (ClsInstD _ ClsInstDecl {cid_poly_ty = ty, cid_binds = binds}) ->
    let instLabel = "instance(" ++ trim (showSDocUnsafe (ppr ty)) ++ ")"
     in concat [extractBindReports fp instLabel ow b | b <- toList binds]
  _ -> []
  where
    trim = take 40 . unwords . words

collectHsFiles :: [FilePath] -> IO (Either String [FilePath])
collectHsFiles paths = do
  parts <- forM paths walkRoot
  case [err | Left err <- parts] of
    (err : _) -> pure (Left err)
    [] -> pure (Right (concat [fs | Right fs <- parts]))
  where
    walkRoot p = do
      isDir <- doesDirectoryExist p
      isFile <- doesFileExist p
      if isDir
        then Right <$> walkDir p
        else if isFile
          then pure (Right [p | ".hs" `isSuffixOf` p])
          else pure (Left ("Scan path does not exist: " ++ p))
    walkDir p = do
      entries <- listDirectory p
      concat <$> forM entries (\e -> do
        let full = p </> e
        d <- doesDirectoryExist full
        if d then walkDir full else pure [full | ".hs" `isSuffixOf` full])

main :: IO ()
main = do
  args <- getArgs
  let cfg0 = parseArgs args defaultConfig
      paths = if null (cfgPaths cfg0) then ["src", "app"] else cfgPaths cfg0
      cfg = cfg0 {cfgPaths = paths}
  filesRes <- collectHsFiles (cfgPaths cfg)
  files <- case filesRes of
    Left err -> hPutStrLn stderr ("FAIL: " ++ err) >> exitFailure
    Right [] -> hPutStrLn stderr "FAIL: No Haskell source files found in scan paths." >> exitFailure
    Right fs -> pure fs
  results <- forM files $ \fp -> do
    parsed <- parseHaskellFile fp
    case parsed of
      Left err -> pure (Left err)
      Right hsMod ->
        case findUnsupportedSyntax fp hsMod of
          (unsupported : _) -> pure (Left unsupported)
          [] ->
            let ow = hasShadowedOtherwise hsMod
             in pure (Right (concatMap (extractDeclReports fp ow) (hsmodDecls hsMod)))
  let parseErrors = [e | Left e <- results]
      reports = concat [rs | Right rs <- results]
  when (not (null parseErrors)) $ do
    mapM_ (hPutStrLn stderr) parseErrors
    exitFailure
  let violations =
        sortBy
          (comparing (\r -> (Down (frNPath r > cfgMaxNPath cfg || frCC r > cfgMaxCC cfg), Down (frCC r), Down (frNPath r))))
          [r | r <- reports, frCC r > cfgMaxCC cfg || frNPath r > cfgMaxNPath cfg]
      sortedAll = sortBy (comparing (\r -> (Down (frCC r), Down (frNPath r)))) reports
      displayList
        | cfgTop cfg > 0 = take (cfgTop cfg) sortedAll
        | cfgShowAll cfg = sortedAll
        | otherwise = violations
  printf
    "Scanned %d production Haskell files, %d functions/methods. Violations (CC > %d or NPath > %d): %d\n"
    (length files)
    (length reports)
    (cfgMaxCC cfg)
    (cfgMaxNPath cfg)
    (length violations)
  forM_ displayList $ \r ->
    printf
      "  CC=%3d  NPath=%12d  %s:%d  %s\n"
      (frCC r)
      (frNPath r)
      (frFile r)
      (frLine r)
      (frName r)
  if null violations
    then exitSuccess
    else exitFailure
  where
    forM_ = flip mapM_
