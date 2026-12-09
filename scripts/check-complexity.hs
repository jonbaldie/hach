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
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Ppr (showSDocUnsafe)
import GHC.Hs
import GHC.LanguageExtensions.Type qualified as Ext
import GHC.Parser qualified as Parser
import GHC.Parser.Header qualified as Header
import GHC.Parser.Lexer qualified as Lexer
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText (sl_fs)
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

parseExtensionTokens :: String -> [String]
parseExtensionTokens src =
  [ tok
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

applyExtensionPragmas :: String -> EnumSet.EnumSet Ext.Extension -> EnumSet.EnumSet Ext.Extension
applyExtensionPragmas src initial = foldl applyTok initial (parseExtensionTokens src)
  where
    applyTok exts = \case
      "NoImplicitPrelude" -> EnumSet.delete Ext.ImplicitPrelude exts
      "ImplicitPrelude" -> EnumSet.insert Ext.ImplicitPrelude exts
      tok -> foldr EnumSet.insert exts (extraExtensions tok)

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

parseHaskellFile :: FilePath -> IO (Either String (EnumSet.EnumSet Ext.Extension, HsModule GhcPs))
parseHaskellFile fp = do
  rawSrc <- readFile' fp
  let exts = applyExtensionPragmas rawSrc baseExtensions
  src <- if EnumSet.member Ext.Cpp exts then preprocessCpp fp else pure rawSrc
  let buf = stringToStringBuffer src
      loc = mkRealSrcLoc (mkFastString fp) 1 1
      opts = mkOpts exts
      (_warns, _hdr) = Header.getOptions opts buf fp
      pstate = Lexer.initParserState opts buf loc
  case Lexer.unP Parser.parseModule pstate of
    Lexer.POk _ (L _ hsMod) -> pure (Right (exts, hsMod))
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

-- Lexical resolution state for Prelude's `otherwise` constant:
-- `osUnqualPrelude` is True only when unqualified `otherwise` resolves to
-- Prelude.otherwise (no NoImplicitPrelude, no hiding/omission, no conflicting
-- explicit unqualified import, no top-level or enclosing lexical shadowing).
-- `osPreludeQuals` lists qualifier names (e.g. "Prelude") that uniquely refer
-- to real Prelude with `otherwise` included and are not aliased by another module.
data OtherwiseScope = OtherwiseScope
  { osUnqualPrelude :: !Bool
  , osPreludeQuals :: ![String]
  }
  deriving (Eq, Show)

shadowUnqual :: OtherwiseScope -> OtherwiseScope
shadowUnqual os = os {osUnqualPrelude = False}

shadowIf :: Bool -> OtherwiseScope -> OtherwiseScope
shadowIf True = shadowUnqual
shadowIf False = id

isAuthenticOtherwiseImport :: ImportDecl GhcPs -> Bool
isAuthenticOtherwiseImport imp =
  let srcMod = moduleNameString (unLoc (ideclName imp))
   in case (ideclPkgQual imp, srcMod) of
        (NoRawPkgQual, "Prelude") -> True
        (RawPkgQual sl, "Prelude") -> unpackFS (sl_fs sl) == "base"
        (RawPkgQual sl, "Data.Bool") -> unpackFS (sl_fs sl) == "base"
        (RawPkgQual sl, "GHC.Base") -> unpackFS (sl_fs sl) == "base"
        (RawPkgQual sl, "GHC.Internal.Base") -> unpackFS (sl_fs sl) == "ghc-internal"
        _ -> False

ieMatchesOtherwise :: LIE GhcPs -> Bool
ieMatchesOtherwise (L _ ie) = case ie of
  IEVar _ (L _ wn) _ -> rdrNameStr (ieWrappedName wn) == "otherwise"
  IEThingAbs _ (L _ wn) _ -> rdrNameStr (ieWrappedName wn) == "otherwise"
  IEThingAll _ (L _ wn) _ -> rdrNameStr (ieWrappedName wn) == "otherwise"
  IEThingWith _ (L _ wn) _ subs _ ->
    rdrNameStr (ieWrappedName wn) == "otherwise"
      || any (\(L _ s) -> rdrNameStr (ieWrappedName s) == "otherwise") subs
  _ -> False

importIncludesOtherwise :: ImportDecl GhcPs -> Bool
importIncludesOtherwise imp = case ideclImportList imp of
  Nothing -> True
  Just (Exactly, L _ ies) -> any ieMatchesOtherwise ies
  Just (EverythingBut, L _ ies) -> not (any ieMatchesOtherwise ies)

fieldLabelIsOtherwise :: LFieldOcc GhcPs -> Bool
fieldLabelIsOtherwise (L _ (FieldOcc _ (L _ r))) = rdrNameStr r == "otherwise"

patBindsOtherwise :: LPat GhcPs -> Bool
patBindsOtherwise (L _ pat) = case pat of
  VarPat _ (L _ r) -> rdrNameStr r == "otherwise"
  AsPat _ (L _ r) p -> rdrNameStr r == "otherwise" || patBindsOtherwise p
  NPlusKPat _ (L _ r) _ _ _ _ -> rdrNameStr r == "otherwise"
  LazyPat _ p -> patBindsOtherwise p
  BangPat _ p -> patBindsOtherwise p
  ParPat _ p -> patBindsOtherwise p
  SigPat _ p _ -> patBindsOtherwise p
  ViewPat _ _ p -> patBindsOtherwise p
  SumPat _ p _ _ -> patBindsOtherwise p
  TuplePat _ ps _ -> any patBindsOtherwise ps
  ListPat _ ps -> any patBindsOtherwise ps
  ConPat {pat_args = details} -> case details of
    PrefixCon _ ps -> any patBindsOtherwise ps
    InfixCon p1 p2 -> patBindsOtherwise p1 || patBindsOtherwise p2
    RecCon (HsRecFields _ flds _) -> any fieldBindsOtherwise flds
  _ -> False
  where
    fieldBindsOtherwise (L _ fld) =
      (hfbPun fld && fieldLabelIsOtherwise (hfbLHS fld))
        || patBindsOtherwise (hfbRHS fld)

bindDefinesOtherwise :: HsBind GhcPs -> Bool
bindDefinesOtherwise = \case
  FunBind {fun_id = L _ r} -> rdrNameStr r == "otherwise"
  VarBind {var_id = r} -> rdrNameStr r == "otherwise"
  PatBind {pat_lhs = p} -> patBindsOtherwise p
  PatSynBind _ (PSB {psb_id = L _ r}) -> rdrNameStr r == "otherwise"

localBindsOtherwise :: HsLocalBinds GhcPs -> Bool
localBindsOtherwise = \case
  HsValBinds _ (ValBinds _ binds _) -> any (\(L _ b) -> bindDefinesOtherwise b) (toList binds)
  _ -> False

stmtsBindOtherwise :: [LStmt GhcPs body] -> Bool
stmtsBindOtherwise = any stmtBinds
  where
    stmtBinds (L _ stmt) = case stmt of
      BindStmt _ pat _ -> patBindsOtherwise pat
      LetStmt _ lbs -> localBindsOtherwise lbs
      RecStmt {recS_stmts = L _ ss} -> stmtsBindOtherwise ss
      ParStmt _ blocks _ _ -> any (\(ParStmtBlock _ ss _ _) -> stmtsBindOtherwise ss) blocks
      TransStmt {trS_stmts = ss} -> stmtsBindOtherwise ss
      _ -> False

dataDeclBindsOtherwise :: forall a. Data a => a -> Bool
dataDeclBindsOtherwise = go
  where
    go :: forall b. Data b => b -> Bool
    go x =
      (case (cast x :: Maybe (FieldOcc GhcPs)) of
         Just (FieldOcc _ (L _ r)) -> rdrNameStr r == "otherwise"
         _ -> False)
      || or (gmapQ go x)

declBindsOtherwise :: LHsDecl GhcPs -> Bool
declBindsOtherwise (L _ decl) = case decl of
  ValD _ b -> bindDefinesOtherwise b
  ForD _ (ForeignImport _ (L _ r) _ _) -> rdrNameStr r == "otherwise"
  TyClD _ ClassDecl {tcdSigs = sigs, tcdMeths = meths} ->
    any sigBindsOtherwise sigs || any (\(L _ b) -> bindDefinesOtherwise b) (toList meths)
  TyClD _ dd@DataDecl {} -> dataDeclBindsOtherwise dd
  _ -> False
  where
    sigBindsOtherwise (L _ (TypeSig _ names _)) = any (\(L _ r) -> rdrNameStr r == "otherwise") names
    sigBindsOtherwise (L _ (ClassOpSig _ _ names _)) = any (\(L _ r) -> rdrNameStr r == "otherwise") names
    sigBindsOtherwise _ = False

moduleOtherwiseScope :: EnumSet.EnumSet Ext.Extension -> HsModule GhcPs -> OtherwiseScope
moduleOtherwiseScope exts hsMod =
  OtherwiseScope
    { osUnqualPrelude = unqualOk
    , osPreludeQuals = safeQuals
    }
  where
    imps = [imp | L _ imp@ImportDecl {} <- hsmodImports hsMod]
    srcMod imp = moduleNameString (unLoc (ideclName imp))
    qualAs imp = maybe (srcMod imp) (moduleNameString . unLoc) (ideclAs imp)
    hasExplicitPrelude = any (\imp -> srcMod imp == "Prelude") imps
    implicitPreludeActive = EnumSet.member Ext.ImplicitPrelude exts && not hasExplicitPrelude

    preludeUnqualImported =
      implicitPreludeActive
        || any (\imp -> isAuthenticOtherwiseImport imp && ideclQualified imp == NotQualified && importIncludesOtherwise imp) imps
    topBindsOtherwise = any declBindsOtherwise (hsmodDecls hsMod)
    unqualOk = preludeUnqualImported && not topBindsOtherwise

    preludeQuals =
      ["Prelude" | implicitPreludeActive]
        ++ [qualAs imp | imp <- imps, isAuthenticOtherwiseImport imp, importIncludesOtherwise imp]
    pollutedQuals =
      [qualAs imp | imp <- imps, not (isAuthenticOtherwiseImport imp), importIncludesOtherwise imp]
    safeQuals = filter (`notElem` pollutedQuals) preludeQuals

isUnqualifiedOtherwise :: LHsExpr GhcPs -> Bool
isUnqualifiedOtherwise (L _ (HsVar _ (L _ (Unqual occ)))) = occNameString occ == "otherwise"
isUnqualifiedOtherwise (L _ (HsPar _ e)) = isUnqualifiedOtherwise e
isUnqualifiedOtherwise _ = False

qualifiedOtherwiseMod :: LHsExpr GhcPs -> Maybe String
qualifiedOtherwiseMod (L _ (HsVar _ (L _ (Qual modName occ))))
  | occNameString occ == "otherwise" = Just (moduleNameString modName)
qualifiedOtherwiseMod (L _ (HsPar _ e)) = qualifiedOtherwiseMod e
qualifiedOtherwiseMod _ = Nothing

isOtherwiseGuard :: OtherwiseScope -> [GuardLStmt GhcPs] -> Bool
isOtherwiseGuard os [L _ (BodyStmt _ e _ _)] =
  exprName e == Just "True"
    || maybe False (`elem` osPreludeQuals os) (qualifiedOtherwiseMod e)
    || (osUnqualPrelude os && isUnqualifiedOtherwise e)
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
patOutcome :: OtherwiseScope -> LPat GhcPs -> (Int, Integer, Integer)
patOutcome os (L _ pat) = case pat of
  WildPat _ -> (0, 1, 0)
  VarPat _ _ -> (0, 1, 0)
  LazyPat _ p ->
    let m = lazyPatExprMetrics os p
     in (mDecisionPoints m, mNPath m, 0)
  BangPat _ p -> patOutcome os p
  ParPat _ p -> patOutcome os p
  AsPat _ (L _ r) p -> patOutcome (shadowIf (rdrNameStr r == "otherwise") os) p
  SigPat _ p _ -> patOutcome os p
  TuplePat _ ps _ ->
    let (dp, sp, fp, _) = matchPatsOutcome os ps
     in (dp, sp, fp)
  ListPat _ ps ->
    let (dp, sp, fp, _) = matchPatsOutcome os ps
     in (1 + dp, sp, 1 + fp)
  ConPat {pat_args = details} ->
    let (dp, sp, fp, _) = matchConPatDetailsOutcome os details
     in (1 + dp, sp, 1 + fp)
  ViewPat _ e p ->
    let em = exprMetrics os e
        (dp, sp, fp) = patOutcome os p
     in (mDecisionPoints em + dp, mNPath em * sp, mNPath em * fp)
  LitPat {} -> (1, 1, 1)
  NPat {} -> (1, 1, 1)
  NPlusKPat {} -> (1, 1, 1)
  SumPat _ p _ _ ->
    let (dp, sp, fp) = patOutcome os p
     in (1 + dp, sp, 1 + fp)
  SplicePat {} -> error "Unsupported SplicePat pattern splice in complexity checker"
  _ -> (0, 1, 0)

matchPatsOutcome :: OtherwiseScope -> [LPat GhcPs] -> (Int, Integer, Integer, OtherwiseScope)
matchPatsOutcome os [] = (0, 1, 0, os)
matchPatsOutcome os (p : ps) =
  let (dp1, s1, f1) = patOutcome os p
      os1 = shadowIf (patBindsOtherwise p) os
      (dp2, s2, f2, os2) = matchPatsOutcome os1 ps
   in (dp1 + dp2, s1 * s2, f1 + s1 * f2, os2)

matchConPatDetailsOutcome :: OtherwiseScope -> HsConPatDetails GhcPs -> (Int, Integer, Integer, OtherwiseScope)
matchConPatDetailsOutcome os = \case
  PrefixCon _ ps -> matchPatsOutcome os ps
  InfixCon p1 p2 -> matchPatsOutcome os [p1, p2]
  RecCon (HsRecFields _ flds _) -> goFields os flds
  where
    goFields curOs [] = (0, 1, 0, curOs)
    goFields curOs (L _ fld : rest)
      | hfbPun fld =
          let nextOs = shadowIf (fieldLabelIsOtherwise (hfbLHS fld)) curOs
           in goFields nextOs rest
      | otherwise =
          let p = hfbRHS fld
              (dp1, s1, f1) = patOutcome curOs p
              nextOs = shadowIf (patBindsOtherwise p) curOs
              (dp2, s2, f2, finalOs) = goFields nextOs rest
           in (dp1 + dp2, s1 * s2, f1 + s1 * f2, finalOs)

patExprOnlyMetrics :: OtherwiseScope -> LPat GhcPs -> Metrics
patExprOnlyMetrics os p =
  let (dp, sp, fp) = patOutcome os p
   in Metrics dp (sp + fp)

lazyPatExprMetrics :: OtherwiseScope -> LPat GhcPs -> Metrics
lazyPatExprMetrics os (L _ pat) = case pat of
  LazyPat _ p -> lazyPatExprMetrics os p
  BangPat _ p -> lazyPatExprMetrics os p
  ParPat _ p -> lazyPatExprMetrics os p
  AsPat _ (L _ r) p -> lazyPatExprMetrics (shadowIf (rdrNameStr r == "otherwise") os) p
  SigPat _ p _ -> lazyPatExprMetrics os p
  TuplePat _ ps _ -> fst (goLazyPats os ps)
  ListPat _ ps -> fst (goLazyPats os ps)
  ConPat {pat_args = details} -> case details of
    PrefixCon _ ps -> fst (goLazyPats os ps)
    InfixCon p1 p2 -> fst (goLazyPats os [p1, p2])
    RecCon (HsRecFields _ flds _) -> fst (goLazyFields os flds)
  ViewPat _ e p -> seqM (exprMetrics os e) (lazyPatExprMetrics os p)
  SumPat _ p _ _ -> lazyPatExprMetrics os p
  _ -> unitM
  where
    goLazyPats curOs [] = (unitM, curOs)
    goLazyPats curOs (p : ps) =
      let m1 = lazyPatExprMetrics curOs p
          nextOs = shadowIf (patBindsOtherwise p) curOs
          (m2, finalOs) = goLazyPats nextOs ps
       in (seqM m1 m2, finalOs)
    goLazyFields curOs [] = (unitM, curOs)
    goLazyFields curOs (L _ fld : rest)
      | hfbPun fld = goLazyFields (shadowIf (fieldLabelIsOtherwise (hfbLHS fld)) curOs) rest
      | otherwise =
          let p = hfbRHS fld
              m1 = lazyPatExprMetrics curOs p
              nextOs = shadowIf (patBindsOtherwise p) curOs
              (m2, finalOs) = goLazyFields nextOs rest
           in (seqM m1 m2, finalOs)

-- Compute (decision points, true-outcome paths, false-outcome paths) for an
-- expression used as a boolean condition. Tracks outcome-specific paths so
-- nested conditions like `if (if a then b else c) then 0 else 1` produce exact
-- acyclic path counts (4 per instance, 4^4 = 256 for 4 sequential instances).
condMetrics :: OtherwiseScope -> LHsExpr GhcPs -> (Int, Integer, Integer)
condMetrics os raw = case reassociateOps (unwrapPar raw) of
  L _ (OpApp _ l op r)
    | exprName op == Just "&&" ->
        let (dl, tl, fl) = condMetrics os l
            (dr, tr, fr) = condMetrics os r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
    | exprName op == Just "||" ->
        let (dl, tl, fl) = condMetrics os l
            (dr, tr, fr) = condMetrics os r
         in (1 + dl + dr, tl + fl * tr, fl * fr)
    | exprName op == Just "$" ->
        let (headFn, args) = collectApp l
         in condAppMetrics raw headFn (args ++ [r])
  L _ (HsIf _ c t e) ->
    let (dc, tc, fc) = condMetrics os c
        (dt, tt, ft) = condMetrics os t
        (de, te, fe) = condMetrics os e
     in (1 + dc + dt + de, tc * tt + fc * te, tc * ft + fc * fe)
  L _ appExpr@(HsApp {}) ->
    let (headFn, args) = collectApp (noLocA appExpr)
     in condAppMetrics raw headFn args
  other -> genericCond other
  where
    condAppMetrics orig headFn args = case (exprName headFn, args) of
      (Just "not", [inner]) ->
        let (d, t, f) = condMetrics os inner
         in (d, f, t)
      (Just "&&", [l, r]) ->
        let (dl, tl, fl) = condMetrics os l
            (dr, tr, fr) = condMetrics os r
         in (1 + dl + dr, tl * tr, fl + tl * fr)
      (Just "||", [l, r]) ->
        let (dl, tl, fl) = condMetrics os l
            (dr, tr, fr) = condMetrics os r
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
      let m = exprMetrics os e
       in (mDecisionPoints m, mNPath m, mNPath m)

    foldAndCond [] = (0, 1, 0)
    foldAndCond [e] = condMetrics os e
    foldAndCond (e : es) =
      let (d1, t1, f1) = condMetrics os e
          (d2, t2, f2) = foldAndCond es
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)

    foldOrCond [] = (0, 0, 1)
    foldOrCond [e] = condMetrics os e
    foldOrCond (e : es) =
      let (d1, t1, f1) = condMetrics os e
          (d2, t2, f2) = foldOrCond es
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

evalAndOrList :: OtherwiseScope -> String -> [LHsExpr GhcPs] -> Metrics
evalAndOrList _ _ [] = unitM
evalAndOrList os _ [e] = exprMetrics os e
evalAndOrList os opName es =
  let (d, t, f) = case opName of
        "&&" -> foldAnd es
        _ -> foldOr es
   in Metrics d (t + f)
  where
    foldAnd [] = (0, 1, 0)
    foldAnd [x] = condMetrics os x
    foldAnd (x : xs) =
      let (d1, t1, f1) = condMetrics os x
          (d2, t2, f2) = foldAnd xs
       in (1 + d1 + d2, t1 * t2, f1 + t1 * f2)
    foldOr [] = (0, 0, 1)
    foldOr [x] = condMetrics os x
    foldOr (x : xs) =
      let (d1, t1, f1) = condMetrics os x
          (d2, t2, f2) = foldOr xs
       in (1 + d1 + d2, t1 + f1 * t2, f1 * f2)

scoreWhen :: OtherwiseScope -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreWhen os cond body =
  let (dc, tc, fc) = condMetrics os cond
      mb = exprMetrics os body
   in Metrics (1 + dc + mDecisionPoints mb) (tc * mNPath mb + fc)

scoreUnless :: OtherwiseScope -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreUnless os cond body =
  let (dc, tc, fc) = condMetrics os cond
      mb = exprMetrics os body
   in Metrics (1 + dc + mDecisionPoints mb) (fc * mNPath mb + tc)

scoreThreeWayCombinator :: OtherwiseScope -> LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs -> Metrics
scoreThreeWayCombinator os b1 b2 scrut =
  let m1 = exprMetrics os b1
      m2 = exprMetrics os b2
      ms = exprMetrics os scrut
   in Metrics
        (1 + mDecisionPoints ms + mDecisionPoints m1 + mDecisionPoints m2)
        (mNPath ms * (mNPath m1 + mNPath m2))

scoreCall :: OtherwiseScope -> LHsExpr GhcPs -> [LHsExpr GhcPs] -> Metrics
scoreCall os headFn args = case (exprName headFn, args) of
  (Just opName, [l, r])
    | isBoolOpName opName ->
        let (dc, tc, fc) = condMetrics os (noLocA (OpApp noExtField l headFn r))
         in Metrics dc (tc + fc)
  _ -> case (isListBoolCombinator headFn, args) of
    (Just opName, [arg]) ->
      case unwrapPar arg of
        L _ (ExplicitList _ es) -> evalAndOrList os opName es
        _ -> seqAll [exprMetrics os headFn, exprMetrics os arg]
    _ -> case (isBranchCombinator headFn, args) of
      (Just CombWhen, cond : body : rest) ->
        seqAll (scoreWhen os cond body : map (exprMetrics os) rest)
      (Just CombUnless, cond : body : rest) ->
        seqAll (scoreUnless os cond body : map (exprMetrics os) rest)
      (Just CombThreeWay, b1 : b2 : scrut : rest) ->
        seqAll (scoreThreeWayCombinator os b1 b2 scrut : map (exprMetrics os) rest)
      _ -> seqAll (exprMetrics os headFn : map (exprMetrics os) args)

exprMetrics :: OtherwiseScope -> LHsExpr GhcPs -> Metrics
exprMetrics os raw = case reassociateOps raw of
  L _ expr -> case expr of
    HsVar {} -> unitM
    HsUnboundVar {} -> unitM
    HsOverLabel {} -> unitM
    HsIPVar {} -> unitM
    HsOverLit {} -> unitM
    HsLit {} -> unitM
    HsLam _ _ mg -> matchGroupMetrics os mg
    HsApp {} ->
      let (headFn, args) = collectApp (noLocA expr)
       in scoreCall os headFn args
    HsAppType _ e _ -> exprMetrics os e
    OpApp _ l op r
      | maybe False isBoolOpName (exprName op) ->
          let (dc, tc, fc) = condMetrics os (noLocA expr)
           in Metrics dc (tc + fc)
      | exprName op == Just "$" ->
          let (headFn, args) = collectApp l
           in scoreCall os headFn (args ++ [r])
      | otherwise -> seqAll [exprMetrics os l, exprMetrics os op, exprMetrics os r]
    NegApp _ e _ -> exprMetrics os e
    HsPar _ e -> exprMetrics os e
    SectionL _ l op -> seqM (exprMetrics os l) (exprMetrics os op)
    SectionR _ op r -> seqM (exprMetrics os op) (exprMetrics os r)
    ExplicitTuple _ args _ ->
      seqAll [exprMetrics os e | Present _ e <- args]
    ExplicitSum _ _ _ e -> exprMetrics os e
    HsCase _ scrut mg ->
      seqM (exprMetrics os scrut) (matchGroupMetrics os mg)
    HsIf _ c t e ->
      let (dc, tc, fc) = condMetrics os c
          mt = exprMetrics os t
          me = exprMetrics os e
       in Metrics
            (1 + dc + mDecisionPoints mt + mDecisionPoints me)
            (tc * mNPath mt + fc * mNPath me)
    HsMultiIf _ grhss -> grhsListMetrics os grhss
    HsLet _ lbs body ->
      let os' = shadowIf (localBindsOtherwise lbs) os
       in seqM (localValueBindsMetrics os' lbs) (exprMetrics os' body)
    HsDo _ flavour (L _ stmts) -> doStmtsMetrics os flavour stmts
    ExplicitList _ es -> seqAll (map (exprMetrics os) es)
    RecordCon _ _ flds -> recFieldsMetrics os flds
    RecordUpd _ e flds -> seqM (exprMetrics os e) (recUpdFieldsMetrics os flds)
    HsGetField _ e _ -> exprMetrics os e
    HsProjection {} -> unitM
    ExprWithTySig _ e _ -> exprMetrics os e
    ArithSeq _ _ info -> case info of
      From e -> exprMetrics os e
      FromThen e1 e2 -> seqM (exprMetrics os e1) (exprMetrics os e2)
      FromTo e1 e2 -> seqM (exprMetrics os e1) (exprMetrics os e2)
      FromThenTo e1 e2 e3 -> seqAll [exprMetrics os e1, exprMetrics os e2, exprMetrics os e3]
    HsTypedBracket _ e -> exprMetrics os e
    HsUntypedBracket {} -> unitM
    HsTypedSplice {} -> error "Unsupported HsTypedSplice in complexity checker"
    HsUntypedSplice {} -> error "Unsupported HsUntypedSplice in complexity checker"
    HsProc {} -> error "Unsupported HsProc arrow syntax in complexity checker"
    HsStatic _ e -> exprMetrics os e
    HsPragE _ _ e -> exprMetrics os e
    HsEmbTy {} -> unitM
    HsForAll {} -> unitM
    HsQual {} -> unitM
    HsFunArr {} -> unitM

recFieldsMetrics :: OtherwiseScope -> HsRecordBinds GhcPs -> Metrics
recFieldsMetrics os (HsRecFields _ flds _) =
  seqAll [exprMetrics os (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

recUpdFieldsMetrics :: OtherwiseScope -> LHsRecUpdFields GhcPs -> Metrics
recUpdFieldsMetrics os = \case
  RegularRecUpdFields _ flds ->
    seqAll [exprMetrics os (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]
  OverloadedRecUpdFields _ flds ->
    seqAll [exprMetrics os (hfbRHS fld) | L _ fld <- flds, not (hfbPun fld)]

-- In a do-block or comprehension, refutable BindStmt patterns (`Just x <- act`)
-- introduce a branch (match success vs failure) and comprehension BodyStmt
-- filters introduce a guard decision.
doStmtsMetrics :: OtherwiseScope -> HsDoFlavour -> [ExprLStmt GhcPs] -> Metrics
doStmtsMetrics os0 flavour stmts = case flavour of
  MDoExpr _ -> goRec os0 (shadowIf (stmtsBindOtherwise stmts) os0) stmts
  _ -> goSeq os0 stmts
  where
    isComp = case flavour of
      ListComp -> True
      MonadComp -> True
      _ -> False

    -- In recursive mdo/rec blocks, GHC renames every BindStmt LHS pattern in
    -- the outer scope (before block binders), while RHS expressions and all
    -- other statements see the recursive block scope.
    goRec _ _ [] = unitM
    goRec osOuter osRec (L _ stmt : rest) = case stmt of
      LastStmt _ e _ _ -> seqM (exprMetrics osRec e) (goRec osOuter osRec rest)
      BindStmt _ pat e ->
        let me = exprMetrics osRec e
            (pdp, psp, pfp) = patOutcome osOuter pat
            restM = goRec osOuter osRec rest
         in Metrics
              (mDecisionPoints me + pdp + mDecisionPoints restM)
              (mNPath me * (psp * mNPath restM + pfp))
      BodyStmt _ e _ _ -> seqM (exprMetrics osRec e) (goRec osOuter osRec rest)
      LetStmt _ lbs -> seqM (localValueBindsMetrics osRec lbs) (goRec osOuter osRec rest)
      RecStmt {recS_stmts = L _ ss} ->
        let osInnerRec = shadowIf (stmtsBindOtherwise ss) osRec
         in seqM (goRec osOuter osInnerRec ss) (goRec osOuter osRec rest)
      ParStmt _ blocks _ _ ->
        let bm = seqAll [goSeq osRec ss | ParStmtBlock _ ss _ _ <- blocks]
         in seqM bm (goRec osOuter osRec rest)
      TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
        let tm = seqAll ([goSeq osRec ss, exprMetrics osRec u] ++ maybe [] ((: []) . exprMetrics osRec) mb)
         in seqM tm (goRec osOuter osRec rest)

    goSeq _ [] = unitM
    goSeq os (L _ stmt : rest) = case stmt of
      LastStmt _ e _ _ -> seqM (exprMetrics os e) (goSeq os rest)
      BindStmt _ pat e ->
        let me = exprMetrics os e
            (pdp, psp, pfp) = patOutcome os pat
            os' = shadowIf (patBindsOtherwise pat) os
            restM = goSeq os' rest
         in Metrics
              (mDecisionPoints me + pdp + mDecisionPoints restM)
              (mNPath me * (psp * mNPath restM + pfp))
      BodyStmt _ e _ _
        | isComp ->
            let (dc, tc, fc) = condMetrics os e
                restM = goSeq os rest
             in Metrics
                  (1 + dc + mDecisionPoints restM)
                  (tc * mNPath restM + fc)
        | otherwise -> seqM (exprMetrics os e) (goSeq os rest)
      LetStmt _ lbs ->
        let os' = shadowIf (localBindsOtherwise lbs) os
         in seqM (localValueBindsMetrics os' lbs) (goSeq os' rest)
      ParStmt _ blocks _ _ ->
        let bm = seqAll [goSeq os ss | ParStmtBlock _ ss _ _ <- blocks]
            os' = shadowIf (any (\(ParStmtBlock _ ss _ _) -> stmtsBindOtherwise ss) blocks) os
         in seqM bm (goSeq os' rest)
      TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
        let os' = shadowIf (stmtsBindOtherwise ss) os
            tm = seqAll ([goSeq os ss, exprMetrics os u] ++ maybe [] ((: []) . exprMetrics os') mb)
         in seqM tm (goSeq os' rest)
      RecStmt {recS_stmts = L _ ss} ->
        let os' = shadowIf (stmtsBindOtherwise ss) os
         in seqM (goRec os os' ss) (goSeq os' rest)

-- Evaluate a comma-separated sequence of guard statements within one GRHS.
-- Returns (decision points from tests, paths that pass all guards, paths that
-- fail one of the guards and fall through to the next branch, scope after guards).
guardSeqOutcome :: OtherwiseScope -> [GuardLStmt GhcPs] -> (Int, Integer, Integer, OtherwiseScope)
guardSeqOutcome os [] = (0, 1, 0, os)
guardSeqOutcome os0 guards = go os0 guards
  where
    go os [] = (0, 1, 0, os)
    go os (s@(L _ stmt) : rest) = case stmt of
      BodyStmt _ e _ _
        | isOtherwiseGuard os [s] -> go os rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics os e
                (dr, tr, fr, osFinal) = go os rest
             in (1 + dc + dr, tc * tr, fc + tc * fr, osFinal)
      BindStmt _ pat e ->
        let me = exprMetrics os e
            (pdp, psp, pfp) = patOutcome os pat
            os' = shadowIf (patBindsOtherwise pat) os
            (dr, tr, fr, osFinal) = go os' rest
         in ( mDecisionPoints me + pdp + dr
            , mNPath me * psp * tr
            , mNPath me * (pfp + psp * fr)
            , osFinal
            )
      LetStmt _ lbs ->
        let os' = shadowIf (localBindsOtherwise lbs) os
            lm = localValueBindsMetrics os' lbs
            (dr, tr, fr, osFinal) = go os' rest
         in (mDecisionPoints lm + dr, mNPath lm * tr, mNPath lm * fr, osFinal)
      LastStmt _ e _ _
        | isOtherwiseGuard os [s] -> go os rest
        | otherwise ->
            let (dc, tc, fc) = condMetrics os e
                (dr, tr, fr, osFinal) = go os rest
             in (1 + dc + dr, tc * tr, fc + tc * fr, osFinal)
      _ -> go os rest

-- Evaluate a chain of guarded RHS branches sequentially, returning both the
-- accepted-branch metrics and the number of guard-failure paths that fall
-- through to a subsequent equation.
grhsListOutcome :: OtherwiseScope -> [LGRHS GhcPs (LHsExpr GhcPs)] -> (Metrics, Integer)
grhsListOutcome os = go
  where
    go [] = (Metrics 0 0, 1)
    go (L _ (GRHS _ guards body) : rest)
      | null guards || isOtherwiseGuard os guards = (exprMetrics os body, 0)
      | otherwise =
          let (dg, tg, fg, osBody) = guardSeqOutcome os guards
              mb = exprMetrics osBody body
              (mr, fall) = go rest
           in ( Metrics
                  (dg + mDecisionPoints mb + mDecisionPoints mr)
                  (tg * mNPath mb + fg * mNPath mr)
              , fg * fall
              )

grhsListMetrics :: OtherwiseScope -> [LGRHS GhcPs (LHsExpr GhcPs)] -> Metrics
grhsListMetrics os grhss =
  let (m, fall) = grhsListOutcome os grhss
   in m {mNPath = mNPath m + fall}

grhssOutcome :: OtherwiseScope -> GRHSs GhcPs (LHsExpr GhcPs) -> (Metrics, Integer)
grhssOutcome os (GRHSs _ grhss lbs) =
  let os' = shadowIf (localBindsOtherwise lbs) os
      (gm, fall) = grhsListOutcome os' grhss
      lm = localValueBindsMetrics os' lbs
   in (seqM gm lm, fall * mNPath lm)

grhssMetrics :: OtherwiseScope -> GRHSs GhcPs (LHsExpr GhcPs) -> Metrics
grhssMetrics os (GRHSs _ grhss lbs) =
  let os' = shadowIf (localBindsOtherwise lbs) os
   in seqM (grhsListMetrics os' grhss) (localValueBindsMetrics os' lbs)

matchGroupMetrics :: OtherwiseScope -> MatchGroup GhcPs (LHsExpr GhcPs) -> Metrics
matchGroupMetrics os (MG _ (L _ matches)) = go matches
  where
    go [] = unitM
    go [L _ m] =
      let pats = unLoc (m_pats m)
          (pm, osBody) = patExprOnlyMetricsList pats
       in seqM pm (grhssMetrics osBody (m_grhss m))
    go (L _ m : rest) =
      let pats = unLoc (m_pats m)
          (patDp, patSucc, patFail, osBody) = matchPatsOutcome os pats
          (gm, guardFall) = grhssOutcome osBody (m_grhss m)
          mr = go rest
          fallPaths = patFail + patSucc * guardFall
          successPaths = patSucc * mNPath gm
          dp = patDp + mDecisionPoints gm + mDecisionPoints mr
          np = successPaths + fallPaths * mNPath mr
       in if fallPaths == 0
            then Metrics (patDp + mDecisionPoints gm) successPaths
            else Metrics dp np
    patExprOnlyMetricsList ps =
      let (dp, sp, fp, osBody) = matchPatsOutcome os ps
       in (Metrics (if fp > 0 then max 0 (dp - countTopRefut os ps) else dp) (max 1 sp), osBody)
    countTopRefut _ [] = 0
    countTopRefut curOs (p : ps) =
      let (_, _, f) = patOutcome curOs p
          nextOs = shadowIf (patBindsOtherwise p) curOs
       in (if f > 0 then 1 else 0) + countTopRefut nextOs ps

-- Fold local 0-arg value bindings into their enclosing function, while local
-- functions that take parameters are reported as their own functions so every
-- function is audited without multiplying unrelated local helpers together.
isParameterizedFunBind :: HsBind GhcPs -> Bool
isParameterizedFunBind FunBind {fun_matches = MG _ (L _ (L _ m : _))} =
  not (null (unLoc (m_pats m)))
isParameterizedFunBind _ = False

localValueBindsMetrics :: OtherwiseScope -> HsLocalBinds GhcPs -> Metrics
localValueBindsMetrics os = \case
  HsValBinds _ (ValBinds _ binds _) ->
    seqAll [bindMetrics os b | L _ b <- toList binds, not (isParameterizedFunBind b)]
  HsValBinds _ (XValBindsLR _) -> unitM
  HsIPBinds _ (IPBinds _ bs) -> seqAll [exprMetrics os e | L _ (IPBind _ _ e) <- bs]
  EmptyLocalBinds _ -> unitM

bindMetrics :: OtherwiseScope -> HsBind GhcPs -> Metrics
bindMetrics os = \case
  FunBind {fun_matches = mg} -> matchGroupMetrics os mg
  PatBind {pat_lhs = p, pat_rhs = rhs} -> seqM (patExprOnlyMetrics os p) (grhssMetrics os rhs)
  VarBind {var_rhs = rhs} -> exprMetrics os rhs
  PatSynBind _ (PSB {psb_def = defPat, psb_dir = ExplicitBidirectional mg}) ->
    seqM (patExprOnlyMetrics os defPat) (matchGroupMetrics os mg)
  PatSynBind _ (PSB {psb_def = defPat}) -> patExprOnlyMetrics os defPat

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
-- view patterns can never escape reporting, while preserving exact lexical
-- `otherwise` scope across matches, where-clauses, let-bindings, guards, and do-blocks.
collectLocalReports :: forall a. Data a => FilePath -> String -> OtherwiseScope -> a -> [FnReport]
collectLocalReports fp prefix = go
  where
    go :: forall b. Data b => OtherwiseScope -> b -> [FnReport]
    go os x
      | Just lb@(L _ bind) <- (cast x :: Maybe (LHsBind GhcPs))
      , isParameterizedFunBind bind =
          extractBindReports fp prefix os lb
      | Just (Match _ _ (L _ pats) grhss) <- (cast x :: Maybe (Match GhcPs (LHsExpr GhcPs))) =
          let (osBody, patReps) = goPats os pats
           in patReps ++ go osBody grhss
      | Just (GRHSs _ grhss lbs) <- (cast x :: Maybe (GRHSs GhcPs (LHsExpr GhcPs))) =
          let os' = shadowIf (localBindsOtherwise lbs) os
           in concatMap (go os') grhss ++ go os' lbs
      | Just (GRHS _ guards body) <- (cast x :: Maybe (GRHS GhcPs (LHsExpr GhcPs))) =
          let (osBody, gReps) = goStmts os guards
           in gReps ++ go osBody body
      | Just (HsLet _ lbs body) <- (cast x :: Maybe (HsExpr GhcPs)) =
          let os' = shadowIf (localBindsOtherwise lbs) os
           in go os' lbs ++ go os' body
      | Just (HsDo _ flavour (L _ stmts)) <- (cast x :: Maybe (HsExpr GhcPs)) =
          case flavour of
            MDoExpr _ -> goRecStmts os (shadowIf (stmtsBindOtherwise stmts) os) stmts
            _ -> snd (goStmts os stmts)
      | Just (AsPat _ (L _ r) p) <- (cast x :: Maybe (Pat GhcPs)) =
          go (shadowIf (rdrNameStr r == "otherwise") os) p
      | Just (TuplePat _ ps _) <- (cast x :: Maybe (Pat GhcPs)) =
          snd (goPats os ps)
      | Just (ListPat _ ps) <- (cast x :: Maybe (Pat GhcPs)) =
          snd (goPats os ps)
      | Just ConPat {pat_args = details} <- (cast x :: Maybe (Pat GhcPs)) =
          goConPatDetails os details
      | otherwise = concat (gmapQ (go os) x)

    goConPatDetails :: OtherwiseScope -> HsConPatDetails GhcPs -> [FnReport]
    goConPatDetails curOs = \case
      PrefixCon _ ps -> snd (goPats curOs ps)
      InfixCon p1 p2 -> snd (goPats curOs [p1, p2])
      RecCon (HsRecFields _ flds _) -> goFields curOs flds
      where
        goFields _ [] = []
        goFields os' (L _ fld : rest)
          | hfbPun fld = goFields (shadowIf (fieldLabelIsOtherwise (hfbLHS fld)) os') rest
          | otherwise =
              let p = hfbRHS fld
                  r1 = go os' p
                  nextOs = shadowIf (patBindsOtherwise p) os'
               in r1 ++ goFields nextOs rest

    goPats :: OtherwiseScope -> [LPat GhcPs] -> (OtherwiseScope, [FnReport])
    goPats curOs [] = (curOs, [])
    goPats curOs (p : ps) =
      let r1 = go curOs p
          nextOs = shadowIf (patBindsOtherwise p) curOs
          (finalOs, rs) = goPats nextOs ps
       in (finalOs, r1 ++ rs)

    goStmts :: OtherwiseScope -> [LStmt GhcPs (LHsExpr GhcPs)] -> (OtherwiseScope, [FnReport])
    goStmts curOs [] = (curOs, [])
    goStmts curOs (L _ stmt : rest) = case stmt of
      BindStmt _ pat e ->
        let r1 = go curOs e ++ go curOs pat
            nextOs = shadowIf (patBindsOtherwise pat) curOs
            (finalOs, rs) = goStmts nextOs rest
         in (finalOs, r1 ++ rs)
      LetStmt _ lbs ->
        let nextOs = shadowIf (localBindsOtherwise lbs) curOs
            r1 = go nextOs lbs
            (finalOs, rs) = goStmts nextOs rest
         in (finalOs, r1 ++ rs)
      RecStmt {recS_stmts = L _ ss} ->
        let nextOs = shadowIf (stmtsBindOtherwise ss) curOs
            r1 = goRecStmts curOs nextOs ss
            (finalOs, rs) = goStmts nextOs rest
         in (finalOs, r1 ++ rs)
      ParStmt _ blocks _ _ ->
        let r1 = concatMap (\(ParStmtBlock _ ss _ _) -> snd (goStmts curOs ss)) blocks
            nextOs = shadowIf (any (\(ParStmtBlock _ ss _ _) -> stmtsBindOtherwise ss) blocks) curOs
            (finalOs, rs) = goStmts nextOs rest
         in (finalOs, r1 ++ rs)
      TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
        let (_, rSs) = goStmts curOs ss
            nextOs = shadowIf (stmtsBindOtherwise ss) curOs
            r1 = rSs ++ go curOs u ++ maybe [] (go nextOs) mb
            (finalOs, rs) = goStmts nextOs rest
         in (finalOs, r1 ++ rs)
      other ->
        let r1 = go curOs other
            (finalOs, rs) = goStmts curOs rest
         in (finalOs, r1 ++ rs)

    goRecStmts :: OtherwiseScope -> OtherwiseScope -> [LStmt GhcPs (LHsExpr GhcPs)] -> [FnReport]
    goRecStmts _ _ [] = []
    goRecStmts osOuter osRec (L _ stmt : rest) = case stmt of
      BindStmt _ pat e ->
        go osRec e ++ go osOuter pat ++ goRecStmts osOuter osRec rest
      LetStmt _ lbs ->
        go osRec lbs ++ goRecStmts osOuter osRec rest
      RecStmt {recS_stmts = L _ ss} ->
        let osInnerRec = shadowIf (stmtsBindOtherwise ss) osRec
         in goRecStmts osOuter osInnerRec ss ++ goRecStmts osOuter osRec rest
      other ->
        go osRec other ++ goRecStmts osOuter osRec rest

patName :: LPat GhcPs -> String
patName (L _ (VarPat _ (L _ r))) = rdrNameStr r
patName (L _ (ParPat _ p)) = patName p
patName p = trim (showSDocUnsafe (ppr p))
  where
    trim = unwords . words . map (\c -> if isSpace c then ' ' else c)

extractBindReports :: FilePath -> String -> OtherwiseScope -> LHsBind GhcPs -> [FnReport]
extractBindReports fp prefix os (L loc bind) = case bind of
  FunBind {fun_id = L _ r, fun_matches = mg} ->
    let m = matchGroupMetrics os mg
        nm = if null prefix then rdrNameStr r else prefix ++ "." ++ rdrNameStr r
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm os mg
  PatBind {pat_lhs = pat, pat_rhs = rhs} ->
    let m = seqM (patExprOnlyMetrics os pat) (grhssMetrics os rhs)
        nm = if null prefix then patName pat else prefix ++ "." ++ patName pat
     in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
          : collectLocalReports fp nm os pat ++ collectLocalReports fp nm os rhs
  PatSynBind _ (PSB {psb_id = L _ r, psb_def = defPat, psb_dir = dir}) ->
    let nm = "pattern(" ++ rdrNameStr r ++ ")"
        defLocals = collectLocalReports fp nm os defPat
        builderReports = case dir of
          ExplicitBidirectional mg ->
            let m = matchGroupMetrics os mg
             in FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m)
                  : collectLocalReports fp nm os mg
          _ -> []
     in builderReports ++ defLocals
  _ -> []

extractDeclReports :: FilePath -> OtherwiseScope -> LHsDecl GhcPs -> [FnReport]
extractDeclReports fp os (L loc decl) = case decl of
  ValD _ b -> extractBindReports fp "" os (L loc b)
  TyClD _ ClassDecl {tcdLName = L _ clsName, tcdMeths = meths} ->
    let clsLabel = "class(" ++ rdrNameStr clsName ++ ")"
     in concat [extractBindReports fp clsLabel os b | b <- toList meths]
  InstD _ (ClsInstD _ ClsInstDecl {cid_poly_ty = ty, cid_binds = binds}) ->
    let instLabel = "instance(" ++ trim (showSDocUnsafe (ppr ty)) ++ ")"
     in concat [extractBindReports fp instLabel os b | b <- toList binds]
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
      Right (exts, hsMod) ->
        case findUnsupportedSyntax fp hsMod of
          (unsupported : _) -> pure (Left unsupported)
          [] ->
            let os = moduleOtherwiseScope exts hsMod
             in pure (Right (concatMap (extractDeclReports fp os) (hsmodDecls hsMod)))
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
