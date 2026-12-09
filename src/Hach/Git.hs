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
import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAlphaNum, isOctDigit, isSpace)
import Data.Either (fromRight)
import Data.List (find, isInfixOf)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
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

gitEscapeTable :: Map.Map Char Word8
gitEscapeTable = Map.fromList
  [ ('a', 7)
  , ('b', 8)
  , ('t', 9)
  , ('n', 10)
  , ('v', 11)
  , ('f', 12)
  , ('r', 13)
  , ('"', 34)
  , ('\\', 92)
  ]

encodeCharUtf8 :: Char -> [Word8]
encodeCharUtf8 = BS.unpack . TE.encodeUtf8 . T.singleton

decodeOctalEscape :: Char -> String -> (Word8, String)
decodeOctalEscape first rest =
  let more = takeWhile isOctDigit (take 2 rest)
      val = List.foldl' (\acc d -> acc * 8 + fromIntegral (digitToInt d)) (fromIntegral (digitToInt first)) more
  in (val, drop (length more) rest)

decodeEscapeSeq :: Char -> String -> ([Word8], String)
decodeEscapeSeq c cs
  | Just b <- Map.lookup c gitEscapeTable = ([b], cs)
  | isOctDigit c = let (b, rest) = decodeOctalEscape c cs in ([b], rest)
  | otherwise = (encodeCharUtf8 c, cs)

-- | Decode git C-style escape sequences (escaped quotes, slashes, whitespace, and octal UTF-8 bytes).
decodeGitEscapes :: Text -> Text
decodeGitEscapes txt =
  fromRight txt (TE.decodeUtf8' (BS.pack (go (T.unpack txt))))
  where
    go [] = []
    go ('\\' : c : cs) = let (bs, rest) = decodeEscapeSeq c cs in bs ++ go rest
    go (c : cs) = encodeCharUtf8 c ++ go cs

skipQuotedString :: String -> Maybe String
skipQuotedString ('"' : cs) = scan cs
  where
    scan [] = Nothing
    scan ('\\' : _ : rest) = scan rest
    scan ('"' : rest) = Just rest
    scan (_ : rest) = scan rest
skipQuotedString _ = Nothing

quotedRenameTarget :: Text -> Maybe Text
quotedRenameTarget rawPath = do
  afterOrig <- skipQuotedString (T.unpack rawPath)
  dest <- T.stripPrefix "->" (T.strip (T.pack afterOrig))
  pure (T.strip dest)

unquotedRenameTarget :: Text -> Maybe Text
unquotedRenameTarget rawPath =
  case T.breakOn " -> " rawPath of
    (_, rest) | not (T.null rest) -> Just (T.strip (T.drop 4 rest))
    _ -> Nothing

-- | Extract the destination path from a git porcelain status line.
-- For rename/copy status codes (containing 'R' or 'C'), extracts the target path
-- after the " -> " separator, handling quoted paths on either side.
-- For all other status codes, returns the single file path.
extractPath :: Text -> Text -> Text
extractPath st rawPath
  | T.any (`elem` ("RC" :: String)) st =
      let target = fromMaybe rawPath (quotedRenameTarget rawPath <|> unquotedRenameTarget rawPath)
      in unquoteGitPath (T.strip target)
  | otherwise = unquoteGitPath (T.strip rawPath)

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

isWorktreeNameChar :: Char -> Bool
isWorktreeNameChar c = isAlphaNum c || c `elem` ("-_." :: String)

worktreeNamePredicates :: [Text -> Bool]
worktreeNamePredicates =
  [ \t -> t == T.strip t
  , not . T.null
  , T.all isWorktreeNameChar
  , \t -> not (any (`T.isPrefixOf` t) ["-", "."])
  , \t -> not (any (`T.isSuffixOf` t) [".", ".lock"])
  , not . (".." `T.isInfixOf`)
  ]

-- | Validate that a worktree name is safe (alphanumeric, no traversal, no leading dashes, no path separators, and no invalid Git ref patterns).
isValidWorktreeName :: Text -> Bool
isValidWorktreeName name = all ($ name) worktreeNamePredicates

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

findCaseCollision :: Text -> [Text] -> Maybe Text
findCaseCollision name = find (\candidate -> T.toLower candidate == T.toLower name && candidate /= name)

checkWorktreeDirCollision :: FilePath -> Text -> IO (Either Text ())
checkWorktreeDirCollision root name = do
  let wtBaseDir = root </> ".agents" </> "worktrees"
  wtBaseExists <- doesDirectoryExist wtBaseDir
  dirEntries <- if wtBaseExists then listDirectory wtBaseDir else pure []
  pure $ case findCaseCollision name (map T.pack dirEntries) of
    Just collidingEntry ->
      Left ("Worktree case collision: existing worktree directory '"
            <> collidingEntry
            <> "' differs in casing from requested '"
            <> name
            <> "'.")
    Nothing -> Right ()

branchMismatchError :: FilePath -> Text -> Text -> Text
branchMismatchError targetPath name currentBranch
  | T.toLower currentBranch == T.toLower name =
      "Worktree case collision: worktree at '"
        <> T.pack targetPath
        <> "' is on branch '"
        <> currentBranch
        <> "', which differs in casing from requested '"
        <> name
        <> "'."
  | otherwise =
      "Worktree branch mismatch: worktree at '"
        <> T.pack targetPath
        <> "' is on branch '"
        <> currentBranch
        <> "', expected '"
        <> name
        <> "'."

validateWorktreeBranch :: FilePath -> Text -> ExitCode -> Text -> Either Text FilePath
validateWorktreeBranch targetPath name ExitSuccess currentBranch
  | not (T.null currentBranch) && currentBranch /= name =
      Left (branchMismatchError targetPath name currentBranch)
validateWorktreeBranch targetPath _ _ _ = Right targetPath

reuseExistingWorktree :: FilePath -> Text -> IO (Either Text FilePath)
reuseExistingWorktree targetPath name = do
  isWorktree <- isWorktreeDirectory targetPath
  if not isWorktree
    then pure (Left ("Failed to create worktree: target path already exists and is not a git worktree: " <> T.pack targetPath))
    else do
      (bCode, bOut, _) <- runGit targetPath ["branch", "--show-current"]
      pure (validateWorktreeBranch targetPath name bCode (T.strip (T.pack bOut)))

worktreeAddArgs :: FilePath -> Text -> [Text] -> [String]
worktreeAddArgs targetPath name localBranches
  | name `elem` localBranches = ["worktree", "add", targetPath, T.unpack name]
  | otherwise = ["worktree", "add", "-b", T.unpack name, targetPath]

createNewWorktree :: FilePath -> FilePath -> Text -> IO (Either Text FilePath)
createNewWorktree root targetPath name = do
  (bCode, bOut, _) <- runGit root ["for-each-ref", "--format=%(refname:short)", "refs/heads/"]
  let localBranches = if bCode == ExitSuccess then T.lines (T.pack bOut) else []
  case findCaseCollision name localBranches of
    Just collidingBranch ->
      pure (Left ("Worktree case collision: git branch '"
                  <> collidingBranch
                  <> "' differs in casing from requested '"
                  <> name
                  <> "'."))
    Nothing -> do
      (code, out, err) <- runGit root (worktreeAddArgs targetPath name localBranches)
      pure $ if code == ExitSuccess
        then Right targetPath
        else Left ("Failed to create worktree: " <> T.pack (if null err then out else err))

-- | Create or reuse a git worktree for a branch or feature name.
createWorktree :: FilePath -> Text -> IO (Either Text FilePath)
createWorktree root name
  | not (isValidWorktreeName name) = pure (Left invalidWorktreeNameError)
  | otherwise = do
      ensureWorktreesExcluded root
      collision <- checkWorktreeDirCollision root name
      case collision of
        Left err -> pure (Left err)
        Right () -> do
          let targetPath = worktreePath root name
          targetExists <- doesDirectoryExist targetPath
          if targetExists
            then reuseExistingWorktree targetPath name
            else createNewWorktree root targetPath name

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
  | not (isValidWorktreeName name) = pure (Left invalidWorktreeNameError)
  | otherwise = do
      collision <- checkWorktreeDirCollision root name
      case collision of
        Left err -> pure (Left err)
        Right () -> do
          let targetPath = worktreePath root name
          (code, out, err) <- runGit root ["worktree", "remove", "--force", targetPath]
          pure $ if code == ExitSuccess
            then Right ()
            else Left ("Failed to remove worktree: " <> T.pack (if null err then out else err))

-- | Create a PR via gh CLI using direct argument vector.
createPullRequest :: FilePath -> Text -> Text -> IO (Either Text Text)
createPullRequest root title body = do
  let procSpec = (proc "gh" ["pr", "create", "--title", T.unpack title, "--body", T.unpack body]) { cwd = Just root }
  res <- trySync (readCreateProcessWithExitCode procSpec "")
  case res of
    Left ex -> pure (Left ("PR creation failed: " <> T.pack (show ex)))
    Right (ExitSuccess, out, _) -> pure (Right (T.strip (T.pack out)))
    Right (ExitFailure _, out, err) -> pure (Left ("gh pr create error: " <> T.pack (if null err then out else err)))
