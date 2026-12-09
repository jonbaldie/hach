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

isOtherwiseGuard :: [String] -> [GuardLStmt GhcPs] -> Bool
isOtherwiseGuard boundVars [L _ (BodyStmt _ e _ _)] =
  case exprName e of
    Just "True" -> True
    Just "otherwise" -> "otherwise" `notElem` boundVars
    _ -> False
isOtherwiseGuard _ _ = False

patBoundVars :: LPat GhcPs -> [String]
patBoundVars (L _ pat) = case pat of
  VarPat _ (L _ r) -> [rdrNameStr r]
  LazyPat _ p -> patBoundVars p
  BangPat _ p -> patBoundVars p
  ParPat _ p -> patBoundVars p
  AsPat _ (L _ r) p -> rdrNameStr r : patBoundVars p
  SigPat _ p _ -> patBoundVars p
  TuplePat _ ps _ -> concatMap patBoundVars ps
  ListPat _ ps -> concatMap patBoundVars ps
  ConPat {pat_args = details} -> concatMap patBoundVars (conPatSubPats details)
  ViewPat _ _ p -> patBoundVars p
  SumPat _ p _ _ -> patBoundVars p
  _ -> []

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

localBindNames :: HsLocalBinds GhcPs -> [String]
localBindNames = \case
  HsValBinds _ (ValBinds _ binds _) -> concatMap (bindNames . unLoc) (toList binds)
  _ -> []
  where
    bindNames = \case
      FunBind {fun_id = L _ r} -> [rdrNameStr r]
      PatBind {pat_lhs = p} -> patBoundVars p
      VarBind {var_id = r} -> [rdrNameStr r]
      PatSynBind _ (PSB {psb_id = L _ r}) -> [rdrNameStr r]
      PatSynBind {} -> []

moduleBindNames :: HsModule GhcPs -> [String]
moduleBindNames hsMod = concatMap (declNames . unLoc) (hsmodDecls hsMod)
  where
    declNames = \case
      ValD _ FunBind {fun_id = L _ r} -> [rdrNameStr r]
      ValD _ PatBind {pat_lhs = p} -> patBoundVars p
      ValD _ VarBind {var_id = r} -> [rdrNameStr r]
      ValD _ (PatSynBind _ (PSB {psb_id = L _ r})) -> [rdrNameStr r]
      _ -> []

-- Compute (decision points, success paths, failure paths) for any pattern,
-- recursing compositionally through tuples, constructors, lists, and view
-- patterns so `(True, True)` has 2 distinct failure paths.
patOutcome :: LPat GhcPs -> (Int, Integer, Integer)
patOutcome (L _ pat) = case pat of
  WildPat _ -> (0, 1, 0)
  VarPat _ _ -> (0, 1, 0)
  LazyPat _ p ->
    let (dp, sp, fp) = patOutcome p
     in (dp, sp + fp, 0)
  BangPat _ p -> patOutcome p
  ParPat _ p -> patOutcome p
  AsPat _ _ p -> patOutcome p
  SigPat _ p _ -> patOutcome p
  TuplePat _ ps _ -> matchPatsOutcome ps
  ListPat _ ps ->
    let (dp, sp, fp) = matchPatsOutcome ps
     in (1 + dp, sp, 1 + fp)
  ConPat {pat_args = details} ->
    let (dp, sp, fp) = matchPatsOutcome (conPatSubPats details)
     in (1 + dp, sp, 1 + fp)
  ViewPat _ e p ->
    let em = exprMetrics e
        (dp, sp, fp) = patOutcome p
     in (mDecisionPoints em + dp, mNPath em * sp, mNPath em * fp)
  LitPat {} -> (1, 1, 1)
  NPat {} -> (1, 1, 1)
  NPlusKPat {} -> (1, 1, 1)
  SumPat _ p _ _ ->
    let (dp, sp, fp) = patOutcome p
     in (1 + dp, sp, 1 + fp)
  SplicePat {} -> error "Unsupported SplicePat pattern splice in complexity checker"
  _ -> (0, 1, 0)

matchPatsOutcome :: [LPat GhcPs] -> (Int, Integer, Integer)
matchPatsOutcome [] = (0, 1, 0)
matchPatsOutcome (p : ps) =
  let (dp1, s1, f1) = patOutcome p
      (dp2, s2, f2) = matchPatsOutcome ps
   in (dp1 + dp2, s1 * s2, f1 + s1 * f2)

patExprOnlyMetrics :: LPat GhcPs -> Metrics
patExprOnlyMetrics p =
  let (dp, sp, fp) = patOutcome p
   in Metrics dp (sp + fp)

conPatSubPats :: HsConPatDetails GhcPs -> [LPat GhcPs]
conPatSubPats = \case
  PrefixCon _ ps -> ps
  InfixCon p1 p2 -> [p1, p2]
  RecCon (HsRecFields _ flds _) -> [hfbRHS fld | L _ fld <- flds, not (hfbPun fld)]

-- Compute (decision points, true-outcome paths, false-outcome paths) for an
-- expression used as a boolean condition. Tracks outcome-specific paths so
-- nested conditions like `if (if a then b else c) then 0 else 1` produce exact
-- acyclic path counts (4 per instance, 4^4 = 256 for 4 sequential instances).
condMetrics :: LHsExpr GhcPs -> (Int, Integer, Integer)
condMetrics raw = case reassociateOps (unwrapPar raw) of
  L _ (OpApp _ l op r)
    | exprName op == Just "&&" ->
        let (dl, tl, fl) = condMetrics l
            (dr, tr, fr) = condMetrics r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
    | exprName op == Just "||" ->
        let (dl, tl, fl) = condMetrics l
            (dr, tr, fr) = condMetrics r
         in (1 + dl + dr, tl + fl * tr, fl * fr)
    | exprName op == Just "$" ->
        let (headFn, args) = collectApp l
         in condAppMetrics raw headFn (args ++ [r])
  L _ (HsIf _ c t e) ->
    let (dc, tc, fc) = condMetrics c
        (dt, tt, ft) = condMetrics t
        (de, te, fe) = condMetrics e
     in (1 + dc + dt + de, tc * tt + fc * te, tc * ft + fc * fe)
  L _ appExpr@(HsApp {}) ->
    let (headFn, args) = collectApp (noLocA appExpr)
     in condAppMetrics raw headFn args
  other -> genericCond other
  where
    condAppMetrics orig headFn args = case (exprName headFn, args) of
      (Just "not", [inner]) ->
        let (d, t, f) = condMetrics inner
         in (d, f, t)
      (Just "&&", [l, r]) ->
        let (dl, tl, fl) = condMetrics l
            (dr, tr, fr) = condMetrics r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
      (Just "||", [l, r]) ->
        let (dl, tl, fl) = condMetrics l
            (dr, tr, fr) = condMetrics r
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
      let m = exprMetrics e
       in (mDecisionPoints m, mNPath m, mNPath m)

    foldAndCond [] = (0, 1, 0)
    foldAndCond [e] = condMetrics e
    foldAndCond (e : es) =
      let (d1, t1, f1) = condMetrics e
          (d2, t2, f2) = foldAndCond es
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)

    foldOrCond [] = (0, 0, 1)
    foldOrCond [e] = condMetrics e
    foldOrCond (e : es) =
      let (d1, t1, f1) = condMetrics e
          (d2, t2, f2) = foldOrCond es
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

evalAndOrList :: String -> [LHsExpr GhcPs] -> Metrics
evalAndOrList _ [] = unitM
evalAndOrList _ [e] = exprMetrics e
evalAndOrList opName es =
  let (d, t, f) = case opName of
        "&&" -> foldAnd es
        _ -> foldOr es
   in Metrics d (t + f)
  where
    foldAnd [] = (0, 1, 0)
    foldAnd [x] = condMetrics x
    foldAnd (x : xs) =
      let (d1, t1, f1) = condMetrics x
          (d2, t2, f2) = foldAnd xs
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)
    foldOr [] = (0, 0, 1)
    foldOr [x] = condMetrics x
    foldOr (x : xs) =
      let (d1, t1, f1) = condMetrics x
          (d2, t2, f2) = foldOr xs
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

scoreWhen :: LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreWhen cond body =
  let (dc, tc, fc) = condMetrics cond
      mb = exprMetrics body
   in Metrics (1 + dc + mDecisionPoints mb) (tc * mNPath mb + fc)

scoreUnless :: LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreUnless cond body =
  let (dc, tc, fc) = condMetrics cond
      mb = exprMetrics body
   in Metrics (1 + dc + mDecisionPoints mb) (fc * mNPath mb + tc)

scoreThreeWayCombinator :: LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreThreeWayCombinator b1 b2 scrut =
  let m1 = exprMetrics b1
      m2 = exprMetrics b2
      ms = exprMetrics scrut
   in Metrics
        (1 + mDecisionPoints ms + mDecisionPoints m1 + mDecisionPoints m2)
        (mNPath ms * (mNPath m1 + mNPath m2))

scoreCall :: LHsExpr GhcPs -> [LHsExpr GhcPs] -> Metrics
scoreCall headFn args = case (exprName headFn, args) of
  (Just opName, [l, r])
    | isBoolOpName opName ->
        let (dc, tc, fc) = condMetrics (noLocA (OpApp noExtField l headFn r))
         in Metrics dc (tc + fc)
  _ -> case (isListBoolCombinator headFn, args) of
    (Just opName, [arg]) ->
      case unwrapPar arg of
        L _ (ExplicitList _ es) -> evalAndOrList opName es
        _ -> seqAll [exprMetrics headFn, exprMetrics arg]
    _ -> case (isBranchCombinator headFn, args) of
      (Just CombWhen, cond : body : rest) ->
        seqAll (scoreWhen cond body : map exprMetrics rest)
      (Just CombUnless, cond : body : rest) ->
        seqAll (scoreUnless cond body : map exprMetrics rest)
      (Just CombThreeWay, b1 : b2 : scrut : rest) ->
        seqAll (scoreThreeWayCombinator b1 b2 scrut : map exprMetrics rest)
      _ -> seqAll (exprMetrics headFn : map exprMetrics args)

exprMetrics :: LHsExpr GhcPs -> Metrics
exprMetrics raw = case reassociateOps raw of
  L _ expr -> case expr of
    HsVar {} -> unitM
    HsUnboundVar {} -> unitM
    HsOverLabel {} -> unitM
    HsIPVar {} -> unitM
    HsOverLit {} -> unitM
    HsLit {} -> unitM
    HsLam _ _ mg -> matchGroupMetrics mg
    HsApp {} ->
      let (headFn, args) = collectApp (noLocA expr)
       in scoreCall headFn args
    HsAppType _ e _ -> exprMetrics e
    OpApp _ l op r
      | maybe False isBoolOpName (exprName op) ->
          let (dc, tc, fc) = condMetrics (noLocA expr)
           in Metrics dc (tc + fc)
      | exprName op == Just "$" ->
          let (headFn, args) = collectApp l
           in scoreCall headFn (args ++ [r])
      | otherwise -> seqAll [exprMetrics l, exprMetrics op, exprMetrics r]
    NegApp _ e _ -> exprMetrics e
    HsPar _ e -> exprMetrics e
    SectionL _ l op -> seqM (exprMetrics l) (exprMetrics op)
    SectionR _ op r -> seqM (exprMetrics op) (exprMetrics r)
    ExplicitTuple _ args _ ->
      seqAll [exprMetrics e | Present _ e <- args]
    ExplicitSum _ _ _ e -> exprMetrics e
    HsCase _ scrut mg ->
      seqM (exprMetrics scrut) (matchGroupMetrics mg)
    HsIf _ c t e ->
      let (dc, tc, fc) = condMetrics c
          mt = exprMetrics t
          me = exprMetrics e
       in Metrics
            (1 + dc + mDecisionPoints mt + mDecisionPoints me)
            (tc * mNPath mt + fc * mNPath me)
    HsMultiIf _ grhss -> grhsListMetrics [] grhss
    HsLet _ lbs body -> seqM (localValueBindsMetrics lbs) (exprMetrics body)
    HsDo _ flavour (L _ stmts) -> doStmtsMetrics flavour stmts
    ExplicitList _ es -> seqAll (map exprMetrics es)
    RecordCon _ _ flds -> recFieldsMetrics flds
    RecordUpd _ e flds -> seqM (exprMetrics e) (recUpdFieldsMetrics flds)
    HsGetField _ e _ -> exprMetrics e
    HsProjection {} -> unitM
    ExprWithTySig _ e _ -> exprMetrics e
    ArithSeq _ _ info -> case info of
      From e -> exprMetrics e
      FromThen e1 e2 -> seqM (exprMetrics e1) (exprMetrics e2)
      FromTo e1 e2 -> seqM (exprMetrics e1) (exprMetrics e2)
      FromThenTo e1 e2 e3 -> seqAll [exprMetrics e1, exprMetrics e2, exprMetrics e3]
    HsTypedBracket _ e -> exprMetrics e
    HsUntypedBracket {} -> unitM
    HsTypedSplice {} -> error "Unsupported HsTypedSplice in complexity checker"
    HsUntypedSplice {} -> error "Unsupported HsUntypedSplice in complexity checker"
    HsProc {} -> error "Unsupported HsProc arrow syntax in complexity checker"
    HsStatic _ e -> exprMetrics e
    HsPragE _ _ e -> exprMetrics e
    HsEmbTy {} -> unitM
    HsForAll {} -> unitM
    HsQual {} -> unitM
    HsFunArr {} -> unitM

recFieldsMetrics :: HsRecordBinds GhcPs -> Metrics
recFieldsMetrics (HsRecFields _ flds _) =
  seqAll [exprMetrics (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

recUpdFieldsMetrics :: LHsRecUpdFields GhcPs -> Metrics
recUpdFieldsMetrics = \case
  RegularRecUpdFields _ flds ->
    seqAll [exprMetrics (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]
  OverloadedRecUpdFields _ flds ->
    seqAll [exprMetrics (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

-- In a do-block or comprehension, refutable BindStmt patterns (`Just x <- act`)
-- introduce a branch (match success vs failure) and comprehension BodyStmt
-- filters introduce a guard decision.
doStmtsMetrics :: HsDoFlavour -> [ExprLStmt GhcPs] -> Metrics
doStmtsMetrics flavour = go
  where
    isComp = case flavour of
      ListComp -> True
      MonadComp -> True
      _ -> False

    go [] = unitM
    go (L _ stmt : rest) = case stmt of
      LastStmt _ e _ _ -> seqM (exprMetrics e) (go rest)
      BindStmt _ pat e ->
        let me = exprMetrics e
            (pdp, psp, pfp) = patOutcome pat
            restM = go rest
         in Metrics
              (mDecisionPoints me + pdp + mDecisionPoints restM)
              (mNPath me * (psp * mNPath restM + pfp))
      BodyStmt _ e _ _
        | isComp ->
            let (dc, tc, fc) = condMetrics e
                restM = go rest
             in Metrics
                  (1 + dc + mDecisionPoints restM)
                  (tc * mNPath restM + fc)
        | otherwise -> seqM (exprMetrics e) (go rest)
      LetStmt _ lbs -> seqM (localValueBindsMetrics lbs) (go rest)
      ParStmt _ blocks _ _ ->
        let bm = seqAll [go ss | ParStmtBlock _ ss _ _ <- blocks]
         in seqM bm (go rest)
      TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
        let tm = seqAll ([go ss, exprMetrics u] ++ maybe [] ((: []) . exprMetrics) mb)
         in seqM tm (go rest)
      RecStmt {recS_stmts = L _ ss} -> seqM (go ss) (go rest)

-- Evaluate a comma-separated sequence of guard statements within one GRHS.
-- Returns (decision points from tests, paths that pass all guards, paths that
-- fail one of the guards and fall through to the next branch).
guardSeqOutcome :: [String] -> [GuardLStmt GhcPs] -> (Int, Integer, Integer)
guardSeqOutcome _ [] = (0, 1, 0)
guardSeqOutcome boundVars guards = go boundVars guards
  where
    go _ [] = (0, 1, 0)
    go bvs (s@(L _ stmt) : rest) = case stmt of
      BodyStmt _ e _ _
        | isOtherwiseGuard bvs [s] -> go bvs rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics e
                (dr, tr, fr) = go bvs rest
             in (1 + dc + dr, tc * tr, fc + tc * fr)
      BindStmt _ pat e ->
        let me = exprMetrics e
            (pdp, psp, pfp) = patOutcome pat
            (dr, tr, fr) = go (patBoundVars pat ++ bvs) rest
         in ( mDecisionPoints me + pdp + dr
            , mNPath me * psp * tr
            , mNPath me * (pfp + psp * fr)
            )
      LetStmt _ lbs ->
        let lm = localValueBindsMetrics lbs
            (dr, tr, fr) = go (localBindNames lbs ++ bvs) rest
         in (mDecisionPoints lm + dr, mNPath lm * tr, mNPath lm * fr)
      LastStmt _ e _ _
        | isOtherwiseGuard bvs [s] -> go bvs rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics e
                (dr, tr, fr) = go bvs rest
             in (1 + dc + dr, tc * tr, fc + tc * fr)
      _ -> go bvs rest

-- Evaluate a chain of guarded RHS branches sequentially, returning both the
-- accepted-branch metrics and the number of guard-failure paths that fall
-- through to a subsequent equation.
grhsListOutcome :: [String] -> [LGRHS GhcPs (LHsExpr GhcPs)] -> (Metrics, Integer)
grhsListOutcome boundVars = go
  where
    go [] = (Metrics 0 0, 1)
    go (L _ (GRHS _ guards body) : rest)
      | null guards || isOtherwiseGuard boundVars guards = (exprMetrics body, 0)
      | otherwise =
          let (dg, tg, fg) = guardSeqOutcome boundVars guards
              mb = exprMetrics body
              (mr, fall) = go rest
           in ( Metrics
                  (dg + mDecisionPoints mb + mDecisionPoints mr)
                  (tg * mNPath mb + fg * mNPath mr)
              , fg * fall
              )

grhsListMetrics :: [String] -> [LGRHS GhcPs (LHsExpr GhcPs)] -> Metrics
grhsListMetrics boundVars grhss =
  let (m, fall) = grhsListOutcome boundVars grhss
   in m {mNPath = mNPath m + fall}

grhssOutcome :: [String] -> GRHSs GhcPs (LHsExpr GhcPs) -> (Metrics, Integer)
grhssOutcome boundVars (GRHSs _ grhss lbs) =
  let bvs = localBindNames lbs ++ boundVars
      (gm, fall) = grhsListOutcome bvs grhss
      lm = localValueBindsMetrics lbs
   in (seqM gm lm, fall * mNPath lm)

grhssMetrics :: [String] -> GRHSs GhcPs (LHsExpr GhcPs) -> Metrics
grhssMetrics boundVars (GRHSs _ grhss lbs) =
  let bvs = localBindNames lbs ++ boundVars
   in seqM (grhsListMetrics bvs grhss) (localValueBindsMetrics lbs)

matchGroupMetricsWith :: [String] -> MatchGroup GhcPs (LHsExpr GhcPs) -> Metrics
matchGroupMetricsWith outerBvs (MG _ (L _ matches)) = go matches
  where
    go [] = unitM
    go [L _ m] =
      let pats = unLoc (m_pats m)
          pm = patExprOnlyMetricsList pats
          bvs = concatMap patBoundVars pats ++ outerBvs
       in seqM pm (grhssMetrics bvs (m_grhss m))
    go (L _ m : rest) =
      let pats = unLoc (m_pats m)
          (patDp, patSucc, patFail) = matchPatsOutcome pats
          bvs = concatMap patBoundVars pats ++ outerBvs
          (gm, guardFall) = grhssOutcome bvs (m_grhss m)
          mr = go rest
          fallPaths = patFail + patSucc * guardFall
          successPaths = patSucc * mNPath gm
          dp = patDp + mDecisionPoints gm + mDecisionPoints mr
          np = successPaths + fallPaths * mNPath mr
       in if fallPaths == 0
            then Metrics (patDp + mDecisionPoints gm) successPaths
            else Metrics dp np
    patExprOnlyMetricsList ps =
      let (dp, sp, fp) = matchPatsOutcome ps
       in Metrics (if fp > 0 then max 0 (dp - countTopRefut ps) else dp) (max 1 sp)
    countTopRefut = length . filter (\p -> let (_, _, f) = patOutcome p in f > 0)

matchGroupMetrics :: MatchGroup GhcPs (LHsExpr GhcPs) -> Metrics
matchGroupMetrics = matchGroupMetricsWith []

-- Fold local 0-arg value bindings into their enclosing function, while local
-- functions that take parameters are reported as their own functions so every
-- function is audited without multiplying unrelated local helpers together.
isParameterizedFunBind :: HsBind GhcPs -> Bool
isParameterizedFunBind FunBind {fun_matches = MG _ (L _ (L _ m : _))} =
  not (null (unLoc (m_pats m)))
isParameterizedFunBind _ = False

localValueBindsMetrics :: HsLocalBinds GhcPs -> Metrics
localValueBindsMetrics = \case
  HsValBinds _ (ValBinds _ binds _) ->
    seqAll [bindMetrics b | L _ b <- toList binds, not (isParameterizedFunBind b)]
  HsValBinds _ (XValBindsLR _) -> unitM
  HsIPBinds _ (IPBinds _ bs) -> seqAll [exprMetrics e | L _ (IPBind _ _ e) <- bs]
  EmptyLocalBinds _ -> unitM

bindMetrics :: HsBind GhcPs -> Metrics
bindMetrics = \case
  FunBind {fun_matches = mg} -> matchGroupMetrics mg
  PatBind {pat_lhs = p, pat_rhs = rhs} -> seqM (patExprOnlyMetrics p) (grhssMetrics (patBoundVars p) rhs)
  VarBind {var_rhs = rhs} -> exprMetrics rhs
  PatSynBind _ (PSB {psb_def = defPat, psb_dir = ExplicitBidirectional mg}) ->
    seqM (patExprOnlyMetrics defPat) (matchGroupMetrics mg)
  PatSynBind _ (PSB {psb_def = defPat}) -> patExprOnlyMetrics defPat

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
collectLocalReports :: forall a. Data a => FilePath -> String -> [String] -> a -> [FnReport]
collectLocalReports fp prefix outerBvs = go
  where
    go :: forall b. Data b => b -> [FnReport]
    go x = case (cast x :: Maybe (LHsBind GhcPs)) of
      Just lb@(L _ bind)
        | isParameterizedFunBind bind -> extractBindReports fp prefix outerBvs lb
      _ -> concat (gmapQ go x)

patName :: LPat GhcPs -> String
patName (L _ (VarPat _ (L _ r))) = rdrNameStr r
patName (L _ (ParPat _ p)) = patName p
patName p = trim (showSDocUnsafe (ppr p))
  where
    trim = unwords . words . map (\c -> if isSpace c then ' ' else c)

extractBindReports :: FilePath -> String -> [String] -> LHsBind GhcPs -> [FnReport]
extractBindReports fp prefix outerBvs (L loc bind) = case bind of
  FunBind {fun_id = L _ r, fun_matches = mg} ->
    let m = matchGroupMetricsWith outerBvs mg
        nm = if null prefix then rdrNameStr r else prefix ++ "." ++ rdrNameStr r
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm outerBvs mg
  PatBind {pat_lhs = pat, pat_rhs = rhs} ->
    let m = seqM (patExprOnlyMetrics pat) (grhssMetrics (patBoundVars pat ++ outerBvs) rhs)
        nm = if null prefix then patName pat else prefix ++ "." ++ patName pat
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm outerBvs pat ++ collectLocalReports fp nm outerBvs rhs
  PatSynBind _ (PSB {psb_id = L _ r, psb_def = defPat, psb_dir = dir}) ->
    let nm = "pattern(" ++ rdrNameStr r ++ ")"
        defLocals = collectLocalReports fp nm outerBvs defPat
        builderReports = case dir of
          ExplicitBidirectional mg ->
            let m = matchGroupMetricsWith outerBvs mg
             in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
                  : collectLocalReports fp nm outerBvs mg
          _ -> []
     in builderReports ++ defLocals
  _ -> []

extractDeclReports :: FilePath -> [String] -> LHsDecl GhcPs -> [FnReport]
extractDeclReports fp modBvs (L loc decl) = case decl of
  ValD _ b -> extractBindReports fp "" modBvs (L loc b)
  TyClD _ ClassDecl {tcdLName = L _ clsName, tcdMeths = meths} ->
    let clsLabel = "class(" ++ rdrNameStr clsName ++ ")"
     in concat [extractBindReports fp clsLabel modBvs b | b <- toList meths]
  InstD _ (ClsInstD _ ClsInstDecl {cid_poly_ty = ty, cid_binds = binds}) ->
    let instLabel = "instance(" ++ trim (showSDocUnsafe (ppr ty)) ++ ")"
     in concat [extractBindReports fp instLabel modBvs b | b <- toList binds]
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
            let modBvs = moduleBindNames hsMod
             in pure (Right (concatMap (extractDeclReports fp modBvs) (hsmodDecls hsMod)))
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
