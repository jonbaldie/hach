{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Git
  ( appendCoAuthor
  , parsePorcelainStatus
  , worktreePath
  , getGitStatus
  , getGitDiff
  , createWorktree
  , removeWorktree
  , isValidWorktreeName
  , isWorktreeDirectory
  , createPullRequest
  ) where

import Hach.Types
import Hach.Exception (trySync)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAlphaNum, isOctDigit, isSpace)
import Data.List (find, isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode(..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.Process (CreateProcess(cwd), proc, readCreateProcessWithExitCode)

-- | Unquote git C-style quoted path and decode escape sequences.
unquoteGitPath :: Text -> Text
unquoteGitPath t
  | T.length t >= 2 && T.head t == '"' && T.last t == '"' =
      let inner = T.init (T.tail t)
      in decodeGitEscapes inner
  | otherwise = t

-- | Decode git C-style escape sequences (escaped quotes, slashes, whitespace, and octal UTF-8 bytes).
decodeGitEscapes :: Text -> Text
decodeGitEscapes txt =
  let bytes = BS.pack (go (T.unpack txt))
  in case TE.decodeUtf8' bytes of
       Right decoded -> decoded
       Left _        -> txt
  where
    go [] = []
    go ('\\':c:cs) = case c of
      'a'  -> 7  : go cs
      'b'  -> 8  : go cs
      't'  -> 9  : go cs
      'n'  -> 10 : go cs
      'v'  -> 11 : go cs
      'f'  -> 12 : go cs
      'r'  -> 13 : go cs
      '"'  -> 34 : go cs
      '\\' -> 92 : go cs
      o | isOctDigit o ->
          let (octDigits, rest) = takeOct 2 cs
              val = foldl (\acc d -> acc * 8 + fromIntegral (digitToInt d)) (fromIntegral (digitToInt o)) octDigits
          in val : go rest
      other -> BS.unpack (TE.encodeUtf8 (T.singleton other)) ++ go cs
    go (c:cs) =
      BS.unpack (TE.encodeUtf8 (T.singleton c)) ++ go cs

    takeOct :: Int -> String -> (String, String)
    takeOct 0 cs = ([], cs)
    takeOct n (d:cs) | isOctDigit d = let (ds, rest) = takeOct (n - 1) cs in (d:ds, rest)
    takeOct _ cs = ([], cs)

-- | Extract the destination path from a git porcelain status line.
-- For rename/copy status codes (containing 'R' or 'C'), extracts the target path
-- after the " -> " separator, handling quoted paths on either side.
-- For all other status codes, returns the single file path.
extractPath :: Text -> Text -> Text
extractPath st rawPath
  | isRenameOrCopy st =
      let target = case T.uncons rawPath of
            Just ('"', _) ->
              case findClosingQuote (T.unpack rawPath) of
                Just afterOrig ->
                  let rest = T.strip (T.pack afterOrig)
                  in case T.stripPrefix "->" rest of
                       Just dest -> T.strip dest
                       Nothing   -> case T.breakOn " -> " rawPath of
                         (_, d) | not (T.null d) -> T.strip (T.drop 4 d)
                         _                       -> rawPath
                Nothing ->
                  case T.breakOn " -> " rawPath of
                    (_, d) | not (T.null d) -> T.strip (T.drop 4 d)
                    _                       -> rawPath
            _ ->
              case T.breakOn " -> " rawPath of
                (_, d) | not (T.null d) -> T.strip (T.drop 4 d)
                _                       -> rawPath
      in unquoteGitPath (T.strip target)
  | otherwise = unquoteGitPath (T.strip rawPath)
  where
    isRenameOrCopy s = T.any (\c -> c == 'R' || c == 'C') s

    findClosingQuote :: String -> Maybe String
    findClosingQuote ('"':cs) = scan cs
      where
        scan [] = Nothing
        scan ('\\':_:rest) = scan rest
        scan ('"':rest) = Just rest
        scan (_:rest) = scan rest
    findClosingQuote _ = Nothing

-- | Append Co-Authored-By attribution trailer to commit message if not already present.
appendCoAuthor :: Text -> Text -> Text
appendCoAuthor msg author =
  let trailer = "Co-Authored-By: " <> author
  in if trailer `T.isInfixOf` msg
       then msg
       else if T.null (T.strip msg)
         then trailer
         else T.stripEnd msg <> "\n\n" <> trailer

-- | Compute isolated worktree directory path under .agents/worktrees/<name>.
worktreePath :: FilePath -> Text -> FilePath
worktreePath root name = root </> ".agents" </> "worktrees" </> T.unpack name

-- | Parse git status --porcelain=v1 output into GitStatusInfo.
-- Splits upstream tracking on "..." rather than "." so branch names with version dots
-- (e.g. "release-1.0", "v2.0") are not prematurely truncated.
parsePorcelainStatus :: Text -> Text -> GitStatusInfo
parsePorcelainStatus defaultBranch raw =
  let ls = T.lines raw
      (mBranch, fileLines) = case ls of
        (firstLine : rest) | "## " `T.isPrefixOf` firstLine ->
            let header = T.drop 3 firstLine
                bName = case T.breakOn "..." header of
                  (b, _) | not (T.null b) -> T.takeWhile (not . isSpace) b
                  _                       -> T.takeWhile (not . isSpace) header
                cleanB = if T.null bName || bName == "HEAD" || "No commits yet" `T.isPrefixOf` header
                           then defaultBranch
                           else bName
            in (cleanB, rest)
        _ -> (defaultBranch, ls)

      parseLine l =
        let trimmed = l
            st = T.take 2 trimmed
            rawPath = T.strip (T.drop 2 trimmed)
            fp = T.unpack (extractPath st rawPath)
        in if T.null (T.strip (T.pack fp))
             then Nothing
             else Just (st, fp)

      entries = [ e | l <- fileLines, Just e <- [parseLine l] ]
      untracked = [ fp | (st, fp) <- entries, st == "??" ]
      modified  = [ fp | (st, fp) <- entries, st /= "??" ]
      isClean   = null untracked && null modified
  in GitStatusInfo
    { gsiBranch    = mBranch
    , gsiClean     = isClean
    , gsiModified  = modified
    , gsiUntracked = untracked
    }

-- | Run git command with direct argument vector (proc) to avoid shell injection.
runGit :: FilePath -> [String] -> IO (ExitCode, String, String)
runGit root args = do
  let procSpec = (proc "git" args) { cwd = Just root }
  res <- trySync (readCreateProcessWithExitCode procSpec "")
  case res of
    Left ex -> pure (ExitFailure 1, "", show ex)
    Right (code, out, err) -> pure (code, out, err)

-- | Fetch current git status.
getGitStatus :: FilePath -> IO GitStatusInfo
getGitStatus root = do
  (code, out, _) <- runGit root ["status", "--porcelain=v1", "-b"]
  if code == ExitSuccess
    then pure (parsePorcelainStatus "HEAD" (T.pack out))
    else pure (GitStatusInfo "unknown" False [] [])

-- | Fetch the working tree's diff against @HEAD@, or a short Git diagnostic.
getGitDiff :: FilePath -> IO (Either Text Text)
getGitDiff root = do
  (headCode, _, headErr) <- runGit root ["rev-parse", "--verify", "--quiet", "HEAD"]
  case headCode of
    ExitSuccess -> diffAgainst "HEAD"
    ExitFailure 1 -> do
      (code, hash, _) <- runGit root ["hash-object", "-t", "tree", "/dev/null"]
      diffAgainst (if code == ExitSuccess then takeWhile (/= '\n') hash else "HEAD")
    ExitFailure _ -> pure (Left (shortDiagnostic headErr))
  where
    diffAgainst baseline = do
      (code, out, err) <- runGit root ["diff", baseline]
      pure $ if code == ExitSuccess
        then Right (T.pack out)
        else Left (shortDiagnostic err)
    shortDiagnostic = T.take 200 . T.stripEnd . T.takeWhile (/= '\n') . T.stripStart . T.pack

-- | Validate that a worktree name is safe (alphanumeric, no traversal, no leading dashes, no path separators, and no invalid Git ref patterns).
isValidWorktreeName :: Text -> Bool
isValidWorktreeName name =
  let stripped = T.strip name
      s = T.unpack stripped
  in name == stripped
     && not (null s)
     && not ("-" `T.isPrefixOf` stripped)
     && not (".." `T.isInfixOf` stripped)
     && not ("." `T.isPrefixOf` stripped)
     && not ("." `T.isSuffixOf` stripped)
     && not (".lock" `T.isSuffixOf` stripped)
     && not (any (\c -> c == '/' || c == '\\' || c == ':') s)
     && all (\c -> isAlphaNum c || c `elem` ['-', '_', '.']) s

invalidWorktreeNameError :: Text
invalidWorktreeNameError =
  "Invalid worktree name: must be alphanumeric and cannot contain path separators, leading dashes, or invalid git ref patterns."

worktreeExcludePattern :: String
worktreeExcludePattern = "/.agents/worktrees/"

ensureWorktreesExcluded :: FilePath -> IO ()
ensureWorktreesExcluded root = do
  (code, out, _) <- runGit root ["rev-parse", "--git-path", "info/exclude"]
  when (code == ExitSuccess) $ do
    let rel = T.unpack (T.strip (T.pack out))
        excludePath = if isAbsolute rel then rel else root </> rel
    createDirectoryIfMissing True (takeDirectory excludePath)
    existing <- trySync (BS.readFile excludePath)
    let content = case existing of
          Left _ -> ""
          Right bs -> case TE.decodeUtf8' bs of
            Right txt -> T.unpack txt
            Left _ -> ""
    unless (worktreeExcludePattern `isInfixOf` content) $ do
      let prefix = if null content || last content == '\n' then "" else "\n"
      appendFile excludePath (prefix <> worktreeExcludePattern <> "\n")

-- | Create or reuse a git worktree for a branch or feature name.
createWorktree :: FilePath -> Text -> IO (Either Text FilePath)
createWorktree root name
  | not (isValidWorktreeName name) =
      pure (Left invalidWorktreeNameError)
  | otherwise = do
      ensureWorktreesExcluded root
      let wtBaseDir = root </> ".agents" </> "worktrees"
          targetPath = worktreePath root name
      wtBaseExists <- doesDirectoryExist wtBaseDir
      dirEntries <- if wtBaseExists
                      then listDirectory wtBaseDir
                      else pure []
      let mCollidingDir = find (\entry ->
            let entryText = T.pack entry
            in T.toLower entryText == T.toLower name && entryText /= name
            ) dirEntries
      case mCollidingDir of
        Just collidingEntry ->
          pure (Left ("Worktree case collision: existing worktree directory '"
                      <> T.pack collidingEntry
                      <> "' differs in casing from requested '"
                      <> name
                      <> "'."))
        Nothing -> do
          targetExists <- doesDirectoryExist targetPath
          if targetExists
            then do
              isWorktree <- isWorktreeDirectory targetPath
              if not isWorktree
                then pure (Left ("Failed to create worktree: target path already exists and is not a git worktree: " <> T.pack targetPath))
                else do
                  (bCode, bOut, _) <- runGit targetPath ["branch", "--show-current"]
                  let currentBranch = T.strip (T.pack bOut)
                  if bCode == ExitSuccess && not (T.null currentBranch) && currentBranch /= name
                    then if T.toLower currentBranch == T.toLower name
                           then pure (Left ("Worktree case collision: worktree at '"
                                            <> T.pack targetPath
                                            <> "' is on branch '"
                                            <> currentBranch
                                            <> "', which differs in casing from requested '"
                                            <> name
                                            <> "'."))
                           else pure (Left ("Worktree branch mismatch: worktree at '"
                                            <> T.pack targetPath
                                            <> "' is on branch '"
                                            <> currentBranch
                                            <> "', expected '"
                                            <> name
                                            <> "'."))
                    else pure (Right targetPath)
            else do
              (bCode, bOut, _) <- runGit root ["for-each-ref", "--format=%(refname:short)", "refs/heads/"]
              let localBranches = if bCode == ExitSuccess then T.lines (T.pack bOut) else []
                  mCollidingBranch = find (\b -> T.toLower b == T.toLower name && b /= name) localBranches
              case mCollidingBranch of
                Just collidingBranch ->
                  pure (Left ("Worktree case collision: git branch '"
                              <> collidingBranch
                              <> "' differs in casing from requested '"
                              <> name
                              <> "'."))
                Nothing -> do
                  let branchExists = name `elem` localBranches
                      args = if branchExists
                               then ["worktree", "add", targetPath, T.unpack name]
                               else ["worktree", "add", "-b", T.unpack name, targetPath]
                  (code, out, err) <- runGit root args
                  if code == ExitSuccess
                    then pure (Right targetPath)
                    else pure (Left ("Failed to create worktree: " <> T.pack (if null err then out else err)))

-- | Check if a directory is an active git worktree (has a .git file pointing to worktrees).
isWorktreeDirectory :: FilePath -> IO Bool
isWorktreeDirectory dir = do
  isFile <- doesFileExist (dir </> ".git")
  if not isFile
    then pure False
    else do
      res <- trySync (readFile (dir </> ".git"))
      case res of
        Left _ -> pure False
        Right content -> pure ("gitdir:" `isInfixOf` content && "worktrees" `isInfixOf` content)

-- | Remove an active git worktree.
removeWorktree :: FilePath -> Text -> IO (Either Text ())
removeWorktree root name
  | not (isValidWorktreeName name) =
      pure (Left invalidWorktreeNameError)
  | otherwise = do
      let wtBaseDir = root </> ".agents" </> "worktrees"
          targetPath = worktreePath root name
      wtBaseExists <- doesDirectoryExist wtBaseDir
      dirEntries <- if wtBaseExists
                      then listDirectory wtBaseDir
                      else pure []
      let mCollidingDir = find (\entry ->
            let entryText = T.pack entry
            in T.toLower entryText == T.toLower name && entryText /= name
            ) dirEntries
      case mCollidingDir of
        Just collidingEntry ->
          pure (Left ("Worktree case collision: existing worktree directory '"
                      <> T.pack collidingEntry
                      <> "' differs in casing from requested '"
                      <> name
                      <> "'."))
        Nothing -> do
          let args = ["worktree", "remove", "--force", targetPath]
          (code, out, err) <- runGit root args
          if code == ExitSuccess
            then pure (Right ())
            else pure (Left ("Failed to remove worktree: " <> T.pack (if null err then out else err)))

-- | Create a PR via gh CLI using direct argument vector.
createPullRequest :: FilePath -> Text -> Text -> IO (Either Text Text)
createPullRequest root title body = do
  let procSpec = (proc "gh" ["pr", "create", "--title", T.unpack title, "--body", T.unpack body]) { cwd = Just root }
  res <- trySync (readCreateProcessWithExitCode procSpec "")
  case res of
    Left ex -> pure (Left ("PR creation failed: " <> T.pack (show ex)))
    Right (ExitSuccess, out, _) -> pure (Right (T.strip (T.pack out)))
    Right (ExitFailure _, out, err) -> pure (Left ("gh pr create error: " <> T.pack (if null err then out else err)))
