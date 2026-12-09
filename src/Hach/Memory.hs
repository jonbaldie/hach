{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Memory
  ( ProjectInitializationResult(..)
  , initializeWorkspaceInstructionsFile
  , loadProjectInstructions
  , loadProjectInstructionsFile
  , Rule(..)
  , parseRuleFile
  , ruleMatchesFiles
  , resolveMemoryImports
  , loadHierarchicalMemory
  , loadRules
  , loadFullMemory
  ) where

import Hach.CredentialStore (readStartupContextBytes)
import Hach.Exception (trySync)
import Hach.Paths (resolveWorkspacePath, workspaceAt)
import Hach.Permissions (matchGlob)
import Control.Exception (bracket, displayException, try)
import Data.Char (isSpace)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , getHomeDirectory
  , listDirectory
  , makeAbsolute
  )
import System.FilePath
  ( (</>)
  , makeRelative
  , splitDirectories
  , takeDirectory
  , takeExtension
  )
import System.IO (hClose)
import System.Posix.IO (OpenFileFlags(..), OpenMode(WriteOnly), defaultFileFlags, fdToHandle, openFd)
import System.IO.Error (isAlreadyExistsError)

-- | Result of attempting to create the project-level Claude instructions file.
-- This belongs to the guidelines domain rather than a presentation layer.
data ProjectInitializationResult
  = ProjectInitialized
  | ProjectAlreadyPresent
  | ProjectInitializationFailed !Text
  deriving (Show, Eq)

-- | Markdown starter instructions written by the project's @/init@ command.
claudeInstructionsTemplate :: Text
claudeInstructionsTemplate = T.unlines
  [ "# Project Guidelines"
  , ""
  , "Add project-specific instructions for the coding agent here."
  , ""
  , "## Development"
  , ""
  , "- Describe how to build and test the project."
  , "- Note conventions or constraints the agent should follow."
  ]

-- | Create 'CLAUDE.md' without replacing an existing file. This operation has
-- no interpreter environment requirement, so it is safe to use during startup.
initializeWorkspaceInstructionsFile :: FilePath -> IO ProjectInitializationResult
initializeWorkspaceInstructionsFile workspace = do
  let target = workspace </> "CLAUDE.md"
  result <- try (initializeTarget target)
  pure $ case (result :: Either IOError ProjectInitializationResult) of
    Right outcome -> outcome
    Left err -> ProjectInitializationFailed (formatFailure target err)
  where
    initializeTarget target = do
      alreadyFile <- doesFileExist target
      alreadyDirectory <- doesDirectoryExist target
      if alreadyFile
        then pure ProjectAlreadyPresent
        else if alreadyDirectory
          then pure (ProjectInitializationFailed
            ("Could not create " <> T.pack target <> ": path is a directory."))
          else do
            createResult <- try (createExclusiveFile target)
            pure $ case (createResult :: Either IOError ()) of
              Right () -> ProjectInitialized
              Left err
                | isAlreadyExistsError err -> ProjectAlreadyPresent
                | otherwise -> ProjectInitializationFailed (formatFailure target err)

    formatFailure target err =
      "Could not create " <> T.pack target <> ": " <> T.pack (displayException err)

    createExclusiveFile target = do
      bracket
        (openFd target WriteOnly (defaultFileFlags { creat = Just 0o644, exclusive = True }) >>= fdToHandle)
        hClose
        (\handle -> TIO.hPutStr handle claudeInstructionsTemplate)

data Rule = Rule
  { ruleFile     :: !FilePath
  , rulePatterns :: ![Text]
  , ruleContent  :: !Text
  } deriving (Show, Eq)

-- | Parse a rule markdown file with frontmatter:
-- ---
-- paths: src/**/*.hs, test/**/*.hs
-- ---
-- <content>
parseRuleFile :: FilePath -> Text -> Maybe Rule
parseRuleFile path raw =
  let ls = T.lines raw
  in case ls of
    (firstLine : rest) | T.strip firstLine == "---" ->
      case break (\l -> T.strip l == "---") rest of
        (fmLines, _delim : bodyLines) ->
          let fields = [ (T.strip k, T.strip (T.drop 1 v))
                       | l <- fmLines
                       , not (T.null (T.strip l))
                       , let (k, v) = T.breakOn ":" l
                       , not (T.null v)
                       ]
              mPaths = lookup "paths" fields
              patterns = case mPaths of
                Just p  -> map (T.strip . cleanQuote) (T.splitOn "," p)
                Nothing -> []
              cleanQuote = T.dropAround (\c -> c == '"' || c == '\'' || isSpace c)
          in Just Rule
            { ruleFile     = path
            , rulePatterns = patterns
            , ruleContent  = T.strip (T.unlines bodyLines)
            }
        _ -> Nothing
    _ -> Nothing

-- | Check whether any of the rule's glob patterns matches any of the given active file paths.
ruleMatchesFiles :: Rule -> [FilePath] -> Bool
ruleMatchesFiles Rule{..} fps
  | null rulePatterns = True
  | otherwise = any (\fp -> any (\pat -> matchGlob pat fp) rulePatterns) fps

data MemoryLine
  = PlainLine !Text
  | ImportDirective !Text !FilePath
  deriving (Eq, Show)

stripQuotesAndSpace :: Text -> Text
stripQuotesAndSpace = T.dropAround (\c -> c `elem` ("\"'" :: String) || isSpace c)

parseMemoryLine :: Text -> MemoryLine
parseMemoryLine line = case T.stripPrefix "@import " (T.strip line) of
  Nothing -> PlainLine line
  Just rawRel ->
    ImportDirective line (T.unpack (stripQuotesAndSpace (T.strip rawRel)))

newtype ValidatedWorkspacePath = ValidatedWorkspacePath FilePath

expandMemoryFile :: FilePath -> Int -> ValidatedWorkspacePath -> IO Text
expandMemoryFile _ depth _ | depth <= 0 = pure ""
expandMemoryFile base depth (ValidatedWorkspacePath safeFp) = do
  exists <- doesFileExist safeFp
  mTxt <- if exists then readFileUtf8 safeFp else pure Nothing
  case mTxt of
    Nothing -> pure ""
    Just txt -> do
      expandedLines <- mapM (expandMemoryLine base (depth - 1) (takeDirectory safeFp)) (T.lines txt)
      pure (T.unlines (concat expandedLines))

expandMemoryLine :: FilePath -> Int -> FilePath -> Text -> IO [Text]
expandMemoryLine base depth dir rawLine = case parseMemoryLine rawLine of
  PlainLine line -> pure [line]
  ImportDirective origLine _ | depth <= 0 ->
    pure ["[Max @import depth exceeded: " <> origLine <> "]"]
  ImportDirective _ cleanRel -> do
    pathRes <- resolveWorkspacePath (workspaceAt base) (dir </> cleanRel)
    case pathRes of
      Left _ -> pure ["[Import denied: path escapes workspace]"]
      Right safeFp -> T.lines <$> expandMemoryFile base depth (ValidatedWorkspacePath safeFp)

-- | Recursively resolve @import directives up to a maximum recursion depth (default 4).
-- Imported paths are resolved relative to the importing file, then rejected
-- unless they remain inside 'baseDir' (typically the workspace root).
resolveMemoryImports :: FilePath -> Int -> FilePath -> IO Text
resolveMemoryImports baseDir maxDepth path = do
  absBase <- makeAbsolute baseDir
  absPath <- makeAbsolute path
  pathRes <- resolveWorkspacePath (workspaceAt absBase) absPath
  case pathRes of
    Left _       -> pure ""
    Right safeFp -> expandMemoryFile absBase maxDepth (ValidatedWorkspacePath safeFp)

-- | Discover the workspace-level instructions file using the public policy:
-- AGENTS.md, then AGENT.md, then CLAUDE.md.
loadProjectInstructionsFile :: FilePath -> IO (Maybe (FilePath, Text))
loadProjectInstructionsFile workspace = do
  mPath <- findInstructionsFile workspace
  case mPath of
    Nothing -> pure Nothing
    Just path -> fmap ((,) (makeRelative workspace path)) <$> readFileUtf8 path

-- | Find the first existing instructions file according to the public policy.
-- Keeping this operation shared ensures flat and hierarchical discovery cannot
-- drift in filename precedence.
findInstructionsFile :: FilePath -> IO (Maybe FilePath)
findInstructionsFile workspace = go ["AGENTS.md", "AGENT.md", "CLAUDE.md"]
  where
    go [] = pure Nothing
    go (name : names) = do
      let path = workspace </> name
      exists <- doesFileExist path
      if exists then pure (Just path) else go names

readFileUtf8 :: FilePath -> IO (Maybe Text)
readFileUtf8 fp = do
  res <- trySync (readStartupContextBytes fp)
  case res of
    Left _ -> pure Nothing
    Right bytes -> pure (Just (TE.decodeUtf8With (\_ _ -> Just ' ') bytes))

-- | Load only the contents of the workspace-level instructions file.
loadProjectInstructions :: FilePath -> IO (Maybe Text)
loadProjectInstructions = fmap (fmap snd) . loadProjectInstructionsFile

-- | Walk directories from workspace root to cwd, loading AGENTS.md, AGENT.md, or CLAUDE.md.
-- Precedence: AGENTS.md is preferred; then AGENT.md; then CLAUDE.md.
loadHierarchicalMemory :: FilePath -> FilePath -> IO [Text]
loadHierarchicalMemory root cwd = do
  let rel = makeRelative root cwd
      dirs = if rel == "." || null rel then [""] else "" : splitDirectories rel
      candidates = [ foldl (</>) root (take i dirs) | i <- [1 .. length dirs] ]
  contents <- mapM loadDirMemory candidates
  pure (catMaybes contents)
  where
    loadDirMemory dir = do
      mPath <- findInstructionsFile dir
      case mPath of
        Nothing -> pure Nothing
        Just path -> Just <$> resolveMemoryImports root 4 path

-- | Load rules matching the active files from .claude/rules/*.md and .agents/rules/*.md.
loadRules :: FilePath -> [FilePath] -> IO [Text]
loadRules root activeFiles = do
  claudeRules <- scanRules (root </> ".claude" </> "rules")
  agentRules  <- scanRules (root </> ".agents" </> "rules")
  let allRules = claudeRules ++ agentRules
      matching = filter (`ruleMatchesFiles` activeFiles) allRules
  pure [ ruleContent r | r <- matching ]
  where
    scanRules dir = do
      exists <- doesDirectoryExist dir
      if not exists
        then pure []
        else do
          entriesRes <- trySync (listDirectory dir)
          case entriesRes of
            Left _ -> pure []
            Right entries -> do
              let mdFiles = [ dir </> e | e <- entries, takeExtension e == ".md" ]
              rules <- mapM loadOne mdFiles
              pure (catMaybes rules)

    loadOne fp = do
      res <- trySync (readStartupContextBytes fp)
      case res of
        Left _ -> pure Nothing
        Right bytes ->
          let txt = TE.decodeUtf8With (\_ _ -> Just ' ') bytes
          in pure (parseRuleFile fp txt)

-- | Load full combined memory: global user memory + hierarchical memory + conditional rules.
loadFullMemory :: FilePath -> [FilePath] -> IO Text
loadFullMemory workspace activeFiles = do
  home <- getHomeDirectory
  mGlobalClaude <- checkFile (home </> ".claude" </> "CLAUDE.md")
  mGlobalAgent  <- checkFile (home </> ".agents" </> "AGENT.md")
  mGlobalAgents <- checkFile (home </> ".agents" </> "AGENTS.md")
  let mGlobal = mGlobalClaude `orMaybe` mGlobalAgent `orMaybe` mGlobalAgents

  hierarchical <- loadHierarchicalMemory workspace workspace
  rules <- loadRules workspace activeFiles

  let parts = catMaybes [mGlobal] ++ hierarchical ++ rules
  pure (T.strip (T.intercalate "\n\n" parts))
  where
    checkFile fp = do
      exists <- doesFileExist fp
      if exists
        then Just <$> resolveMemoryImports (takeDirectory fp) 4 fp
        else pure Nothing
    orMaybe (Just a) _ = Just a
    orMaybe Nothing b  = b
