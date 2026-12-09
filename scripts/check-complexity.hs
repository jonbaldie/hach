{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM, when)
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (isSuffixOf, sortBy)
import Data.Maybe (catMaybes)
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
import System.Directory (doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeFileName)
import System.IO (hClose, openTempFile, readFile')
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

extraExtension :: String -> Maybe Ext.Extension
extraExtension = \case
  "CPP" -> Just Ext.Cpp
  "MagicHash" -> Just Ext.MagicHash
  "UnboxedTuples" -> Just Ext.UnboxedTuples
  "TemplateHaskell" -> Just Ext.TemplateHaskell
  "QuasiQuotes" -> Just Ext.QuasiQuotes
  "RecursiveDo" -> Just Ext.RecursiveDo
  "Arrows" -> Just Ext.Arrows
  "NegativeLiterals" -> Just Ext.NegativeLiterals
  "OverloadedLists" -> Just Ext.OverloadedLists
  "StrictData" -> Just Ext.StrictData
  "Strict" -> Just Ext.Strict
  "PackageImports" -> Just Ext.PackageImports
  "CApiFFI" -> Just Ext.CApiFFI
  "InterruptibleFFI" -> Just Ext.InterruptibleFFI
  "NondecreasingIndentation" -> Just Ext.NondecreasingIndentation
  "UnicodeSyntax" -> Just Ext.UnicodeSyntax
  "LexicalNegation" -> Just Ext.LexicalNegation
  "OrPatterns" -> Just Ext.OrPatterns
  _ -> Nothing

parseExtensionPragmas :: String -> [Ext.Extension]
parseExtensionPragmas src =
  catMaybes
    [ extraExtension tok
    | line <- take 40 (lines src)
    , "{-#" `isInfixOfStr` line && "LANGUAGE" `isInfixOfStr` line
    , tok <- splitTokens line
    ]
  where
    isInfixOfStr needle haystack = any (isPrefixOfStr needle) (tailsStr haystack)
    isPrefixOfStr [] _ = True
    isPrefixOfStr _ [] = False
    isPrefixOfStr (x : xs) (y : ys) = x == y && isPrefixOfStr xs ys
    tailsStr [] = [[]]
    tailsStr s@(_ : xs) = s : tailsStr xs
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

isBoolOp :: LHsExpr GhcPs -> Bool
isBoolOp (L _ (HsVar _ (L _ r))) = rdrNameStr r `elem` ["&&", "||"]
isBoolOp (L _ (HsPar _ e)) = isBoolOp e
isBoolOp _ = False

isBranchCombinator :: LHsExpr GhcPs -> Maybe Int
isBranchCombinator (L _ (HsVar _ (L _ r))) = case rdrNameStr r of
  "when" -> Just 2
  "unless" -> Just 2
  "bool" -> Just 3
  "maybe" -> Just 3
  "either" -> Just 3
  _ -> Nothing
isBranchCombinator (L _ (HsPar _ e)) = isBranchCombinator e
isBranchCombinator _ = Nothing

isOtherwiseGuard :: [GuardLStmt GhcPs] -> Bool
isOtherwiseGuard [L _ (BodyStmt _ (L _ (HsVar _ (L _ r))) _ _)] =
  rdrNameStr r `elem` ["otherwise", "True"]
isOtherwiseGuard _ = False

collectApp :: LHsExpr GhcPs -> (LHsExpr GhcPs, [LHsExpr GhcPs])
collectApp = go []
  where
    go args (L _ (HsApp _ f x)) = go (x : args) f
    go args (L _ (HsAppType _ f _)) = go args f
    go args (L _ (HsPar _ e)) = go args e
    go args f = (f, args)

exprMetrics :: LHsExpr GhcPs -> Metrics
exprMetrics (L _ expr) = case expr of
  HsVar {} -> unitM
  HsUnboundVar {} -> unitM
  HsOverLabel {} -> unitM
  HsIPVar {} -> unitM
  HsOverLit {} -> unitM
  HsLit {} -> unitM
  HsLam _ _ mg -> matchGroupMetrics mg
  HsApp {} ->
    let (headFn, args) = collectApp (noLocA expr)
     in case (isBranchCombinator headFn, args) of
          (Just 2, cond : body : rest) ->
            let mc = exprMetrics cond
                mb = exprMetrics body
                branchM = Metrics (1 + mDecisionPoints mc + mDecisionPoints mb) ((mNPath mc - 1) + mNPath mb + 1)
             in seqAll (branchM : map exprMetrics rest)
          (Just 3, b1 : b2 : scrut : rest) ->
            let m1 = exprMetrics b1
                m2 = exprMetrics b2
                ms = exprMetrics scrut
                branchM = Metrics (1 + mDecisionPoints ms + mDecisionPoints m1 + mDecisionPoints m2) (mNPath ms * (mNPath m1 + mNPath m2))
             in seqAll (branchM : map exprMetrics rest)
          _ -> seqAll (exprMetrics headFn : map exprMetrics args)
  HsAppType _ e _ -> exprMetrics e
  OpApp _ l op r
    | isBoolOp op ->
        let ml = exprMetrics l
            mr = exprMetrics r
         in Metrics (1 + mDecisionPoints ml + mDecisionPoints mr) (mNPath ml + mNPath mr)
    | otherwise ->
        case op of
          L _ (HsVar _ (L _ o))
            | rdrNameStr o == "$" ->
                let (headFn, args) = collectApp l
                 in case (isBranchCombinator headFn, args) of
                      (Just 2, [cond]) ->
                        let mc = exprMetrics cond
                            mb = exprMetrics r
                         in Metrics (1 + mDecisionPoints mc + mDecisionPoints mb) ((mNPath mc - 1) + mNPath mb + 1)
                      (Just 3, [b1, b2]) ->
                        let m1 = exprMetrics b1
                            m2 = exprMetrics b2
                            ms = exprMetrics r
                         in Metrics (1 + mDecisionPoints ms + mDecisionPoints m1 + mDecisionPoints m2) (mNPath ms * (mNPath m1 + mNPath m2))
                      _ -> seqAll [exprMetrics l, exprMetrics op, exprMetrics r]
          _ -> seqAll [exprMetrics l, exprMetrics op, exprMetrics r]
  NegApp _ e _ -> exprMetrics e
  HsPar _ e -> exprMetrics e
  SectionL _ l op -> seqM (exprMetrics l) (exprMetrics op)
  SectionR _ op r -> seqM (exprMetrics op) (exprMetrics r)
  ExplicitTuple _ args _ ->
    seqAll [exprMetrics e | Present _ e <- args]
  ExplicitSum _ _ _ e -> exprMetrics e
  HsCase _ scrut mg ->
    let ms = exprMetrics scrut
        mm = matchGroupMetrics mg
     in seqM ms mm
  HsIf _ c t e ->
    let mc = exprMetrics c
        mt = exprMetrics t
        me = exprMetrics e
     in Metrics
          (1 + mDecisionPoints mc + mDecisionPoints mt + mDecisionPoints me)
          ((mNPath mc - 1) + mNPath mt + mNPath me)
  HsMultiIf _ grhss -> grhsListMetrics grhss
  HsLet _ lbs body -> seqM (localBindsMetrics lbs) (exprMetrics body)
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
  HsTypedSplice _ e -> exprMetrics e
  HsUntypedSplice {} -> unitM
  HsProc {} -> unitM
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

doStmtsMetrics :: HsDoFlavour -> [ExprLStmt GhcPs] -> Metrics
doStmtsMetrics flavour stmts = seqAll (map (stmtMetrics isComp) stmts)
  where
    isComp = case flavour of
      ListComp -> True
      MonadComp -> True
      _ -> False

stmtMetrics :: Bool -> ExprLStmt GhcPs -> Metrics
stmtMetrics isComp (L _ stmt) = case stmt of
  LastStmt _ e _ _ -> exprMetrics e
  BindStmt _ _ e -> exprMetrics e
  BodyStmt _ e _ _ ->
    let me = exprMetrics e
     in if isComp
          then Metrics (1 + mDecisionPoints me) (mNPath me + 1)
          else me
  LetStmt _ lbs -> localBindsMetrics lbs
  ParStmt _ blocks _ _ -> seqAll [seqAll (map (stmtMetrics isComp) ss) | ParStmtBlock _ ss _ _ <- blocks]
  TransStmt {trS_stmts = ss, trS_using = u, trS_by = mb} ->
    seqAll (map (stmtMetrics isComp) ss ++ [exprMetrics u] ++ maybe [] ((: []) . exprMetrics) mb)
  RecStmt {recS_stmts = L _ ss} -> seqAll (map (stmtMetrics isComp) ss)

guardStmtMetrics :: GuardLStmt GhcPs -> Metrics
guardStmtMetrics (L _ stmt) = case stmt of
  BodyStmt _ e _ _ -> exprMetrics e
  BindStmt _ _ e -> exprMetrics e
  LetStmt _ lbs -> localBindsMetrics lbs
  LastStmt _ e _ _ -> exprMetrics e
  _ -> unitM

grhsBranchMetrics :: LGRHS GhcPs (LHsExpr GhcPs) -> Metrics
grhsBranchMetrics (L _ (GRHS _ guards body)) =
  let mg = seqAll (map guardStmtMetrics guards)
      mb = exprMetrics body
      guardExtraNP = if null guards || isOtherwiseGuard guards then 0 else mNPath mg - 1
   in Metrics (mDecisionPoints mg + mDecisionPoints mb) (guardExtraNP + mNPath mb)

grhsListMetrics :: [LGRHS GhcPs (LHsExpr GhcPs)] -> Metrics
grhsListMetrics [] = unitM
grhsListMetrics [single] = grhsBranchMetrics single
grhsListMetrics branches =
  let ms = map grhsBranchMetrics branches
      dp = (length branches - 1) + sum (map mDecisionPoints ms)
      np = sum (map mNPath ms)
   in Metrics dp np

grhssMetrics :: GRHSs GhcPs (LHsExpr GhcPs) -> Metrics
grhssMetrics (GRHSs _ grhss lbs) =
  seqM (grhsListMetrics grhss) (localBindsMetrics lbs)

matchGroupMetrics :: MatchGroup GhcPs (LHsExpr GhcPs) -> Metrics
matchGroupMetrics (MG _ (L _ matches)) = case matches of
  [] -> unitM
  [L _ m] -> grhssMetrics (m_grhss m)
  _ ->
    let matchResults = map (grhssMetrics . m_grhss . unLoc) matches
        branchDecisionPts = length matches - 1
        dp = branchDecisionPts + sum (map mDecisionPoints matchResults)
        np = sum (map mNPath matchResults)
     in Metrics dp np

localBindsMetrics :: HsLocalBinds GhcPs -> Metrics
localBindsMetrics = \case
  HsValBinds _ (ValBinds _ binds _) -> seqAll (map (bindMetrics . unLoc) (toList binds))
  HsValBinds _ (XValBindsLR _) -> unitM
  HsIPBinds _ (IPBinds _ bs) -> seqAll [exprMetrics e | L _ (IPBind _ _ e) <- bs]
  EmptyLocalBinds _ -> unitM

bindMetrics :: HsBind GhcPs -> Metrics
bindMetrics = \case
  FunBind {fun_matches = mg} -> matchGroupMetrics mg
  PatBind {pat_rhs = rhs} -> grhssMetrics rhs
  VarBind {var_rhs = rhs} -> exprMetrics rhs
  PatSynBind {} -> unitM

patName :: LPat GhcPs -> String
patName (L _ (VarPat _ (L _ r))) = rdrNameStr r
patName (L _ (ParPat _ p)) = patName p
patName p = trim (showSDocUnsafe (ppr p))
  where
    trim = unwords . words . map (\c -> if isSpace c then ' ' else c)

extractBindReport :: FilePath -> String -> LHsBind GhcPs -> Maybe FnReport
extractBindReport fp prefix (L loc bind) = case bind of
  FunBind {fun_id = L _ r, fun_matches = mg} ->
    let m = matchGroupMetrics mg
        nm = if null prefix then rdrNameStr r else prefix ++ "." ++ rdrNameStr r
     in Just (FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m))
  PatBind {pat_lhs = pat, pat_rhs = rhs} ->
    let m = grhssMetrics rhs
        nm = if null prefix then patName pat else prefix ++ "." ++ patName pat
     in Just (FnReport fp (spanLine (locA loc)) nm (1 + mDecisionPoints m) (mNPath m))
  _ -> Nothing

extractDeclReports :: FilePath -> LHsDecl GhcPs -> [FnReport]
extractDeclReports fp (L loc decl) = case decl of
  ValD _ b -> catMaybes [extractBindReport fp "" (L loc b)]
  TyClD _ ClassDecl {tcdLName = L _ clsName, tcdMeths = meths} ->
    let clsLabel = "class(" ++ rdrNameStr clsName ++ ")"
     in catMaybes [extractBindReport fp clsLabel b | b <- toList meths]
  InstD _ (ClsInstD _ ClsInstDecl {cid_poly_ty = ty, cid_binds = binds}) ->
    let instLabel = "instance(" ++ trim (showSDocUnsafe (ppr ty)) ++ ")"
     in catMaybes [extractBindReport fp instLabel b | b <- toList binds]
  _ -> []
  where
    trim = take 40 . unwords . words

collectHsFiles :: [FilePath] -> IO [FilePath]
collectHsFiles paths = concat <$> forM paths walk
  where
    walk p = do
      isDir <- doesDirectoryExist p
      if isDir
        then do
          entries <- listDirectory p
          concat <$> forM entries (\e -> walk (p </> e))
        else do
          isFile <- doesFileExist p
          pure [p | isFile && ".hs" `isSuffixOf` p]

main :: IO ()
main = do
  args <- getArgs
  let cfg0 = parseArgs args defaultConfig
      paths = if null (cfgPaths cfg0) then ["src", "app"] else cfgPaths cfg0
      cfg = cfg0 {cfgPaths = paths}
  files <- collectHsFiles (cfgPaths cfg)
  results <- forM files $ \fp -> do
    parsed <- parseHaskellFile fp
    case parsed of
      Left err -> pure (Left err)
      Right hsMod -> pure (Right (concatMap (extractDeclReports fp) (hsmodDecls hsMod)))
  let parseErrors = [e | Left e <- results]
      reports = concat [rs | Right rs <- results]
  when (not (null parseErrors)) $ do
    mapM_ putStrLn parseErrors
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
