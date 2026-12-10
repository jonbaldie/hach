{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Permissions
  ( evalPermission
  , evalPermissionForAuthority
  , evalPermissionForAuthorityPaths
  , isProtectedPath
  , extractPathArg
  , matchGlob
  , matchStarGlob
  , matchRule
  , cyclePermissionMode
  ) where

import Hach.Types
import Hach.Paths (collapseLogicalPath, isProtectedPath, matchStarGlob)
import Hach.Tools (resolveTool, resolveToolIdentity, resolvedToolAuthority, resolvedToolCanonicalName, toolNameSpellings)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BSL
import Data.List (tails)
import qualified Data.Map.Lazy as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Monoid (First(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | Cycle through the available permission modes.
cyclePermissionMode :: PermissionMode -> PermissionMode
cyclePermissionMode = \case
  ModeDefault           -> ModeAcceptEdits
  ModeAcceptEdits       -> ModePlan
  ModePlan              -> ModeAuto
  ModeAuto              -> ModeDontAsk
  ModeDontAsk           -> ModeBypassPermissions
  ModeBypassPermissions -> ModeDefault

-- | Extract a target path argument from a JSON tool call argument object.
extractPathArg :: Aeson.Value -> Maybe FilePath
extractPathArg (Aeson.Object km) =
  let lookupKeys = ["path", "file", "target", "filePath"]
      findVal = listToMaybe [ T.unpack t | k <- lookupKeys, Just (Aeson.String t) <- [KM.lookup k km] ]
  in findVal
extractPathArg _ = Nothing

-- | Glob tokens. Lexing order matches the original backtracking matcher:
-- @**/@ first, then @**@, then @*@, then a literal character.
data GlobTok
  = Lit Char
  | Star        -- ^ '*'  : any run of non-'/' characters (including empty)
  | DStar       -- ^ '**' : any run of characters, including '/'
  | DStarSlash  -- ^ '**/': zero or more complete directory segments
  deriving (Eq, Show)

tokenizeGlob :: String -> [GlobTok]
tokenizeGlob []           = []
tokenizeGlob ('*' : rest) = let (tok, after) = tokenizeStar rest in tok : tokenizeGlob after
tokenizeGlob (c : rest)   = Lit c : tokenizeGlob rest

tokenizeStar :: String -> (GlobTok, String)
tokenizeStar rest = case rest of
  '*' : after -> case after of
    '/' : xs -> (DStarSlash, xs)
    _        -> (DStar, after)
  _ -> (Star, rest)

-- | Glob matcher supporting '*' and '**'.
--
-- @**/@ matches zero or more complete directory segments.
-- @**@ matches any characters, including @'/'@.
-- @*@ matches any characters within a directory segment (does not cross @'/'@).
--
-- Implemented as a lazy DP over 'tails' of the token and path lists so
-- the work is O(|pattern| · |path|) instead of exponential backtracking.
matchGlob :: Text -> FilePath -> Bool
matchGlob pat fp = matchToks (tokenizeGlob (T.unpack pat)) fp

matchLitChar :: Char -> String -> [(Int, Int)]
matchLitChar c (t : _) | t == c = [(1, 1)]
matchLitChar _ _                = []

consumeWhen :: (Char -> Bool) -> String -> [(Int, Int)]
consumeWhen predicate (t : _) | predicate t = [(0, 1)]
consumeWhen _ _                             = []

globStepDeltas :: GlobTok -> String -> [(Int, Int)]
globStepDeltas tok tgt = case tok of
  Lit c      -> matchLitChar c tgt
  Star       -> (1, 0) : consumeWhen (/= '/') tgt
  DStar      -> (1, 0) : consumeWhen (const True) tgt
  DStarSlash -> (1, 0) : nextDirSegment tgt

nextDirSegment :: String -> [(Int, Int)]
nextDirSegment tgt = case break (== '/') tgt of
  (pre, '/' : _) -> [(0, length pre + 1)]
  _              -> []

-- | Lazy DP over remaining-token / remaining-path suffixes.
-- Cells are addressed by the 'tails' offset, never by partial '!!'.
matchToks :: [GlobTok] -> String -> Bool
matchToks toks target = cell 0 0
  where
    table :: Map.Map (Int, Int) Bool
    table = Map.fromList
      [ ((i, j), eval i j ts tgt)
      | (i, ts)  <- zip [0..] (tails toks)
      , (j, tgt) <- zip [0..] (tails target)
      ]

    cell i j = Map.findWithDefault False (i, j) table

    eval _ _ [] tgt = null tgt
    eval i j (tok : _) tgt =
      any (\(di, dj) -> cell (i + di) (j + dj)) (globStepDeltas tok tgt)

ruleMatchesTool :: Maybe Text -> Text -> Bool
ruleMatchesTool Nothing _ = True
ruleMatchesTool (Just t) tool =
  t == "*" || T.toLower t `elem` map T.toLower (toolNameSpellings tool)

ruleMatchesPath :: Maybe Text -> Maybe FilePath -> Bool
ruleMatchesPath Nothing _ = True
ruleMatchesPath (Just glob) (Just p) =
  matchGlob (T.toLower glob) (T.unpack (T.toLower (T.pack (collapseLogicalPath p))))
ruleMatchesPath (Just _) Nothing = False

ruleDecision :: RuleAction -> Text -> PermissionDecision
ruleDecision action tool = case action of
  RuleAllow -> PermAllow
  RuleAsk   -> PermAsk ("Approval required by rule for " <> tool)
  RuleDeny  -> PermDeny ("Denied by permission rule for " <> tool)

-- | Check if a single rule matches the given tool and path.
matchRule :: PermissionRule -> Text -> Maybe FilePath -> Maybe PermissionDecision
matchRule PermissionRule{..} tool mPath
  | ruleMatchesTool prTool tool && ruleMatchesPath prPathGlob mPath =
      Just (ruleDecision prAction tool)
  | otherwise = Nothing

-- | Evaluate permission for a tool invocation given the current mode, rules, tool name, and arguments.
evalPermission
  :: PermissionMode
  -> [PermissionRule]
  -> Text
  -> Aeson.Value
  -> PermissionDecision
evalPermission mode rules tool args
  = case resolveTool (ToolCall "" tool (TE.decodeUtf8 (BSL.toStrict (Aeson.encode args)))) of
      Just (Right resolved) ->
        evalPermissionForAuthorityAs mode rules (resolvedToolCanonicalName resolved) tool args (resolvedToolAuthority resolved)
      _ | Just (canonical, authority) <- resolveToolIdentity tool ->
        evalPermissionForAuthorityAs mode rules canonical tool args authority
      _ -> fallback
  where
    fallback = case mode of
      ModeBypassPermissions -> PermAllow
      ModeDontAsk -> PermAllow
      ModePlan -> PermDeny "Plan mode is read-only. Tool execution denied."
      ModeAuto -> PermAsk ("Auto mode requires approval for: " <> tool)
      _ -> PermAsk ("Tool execution requires approval: " <> tool)

-- | Evaluate a capability after the registry has resolved its authority.
-- Rules match every registered spelling of the resolved tool.
evalPermissionForAuthority
  :: PermissionMode
  -> [PermissionRule]
  -> Text
  -> Aeson.Value
  -> ToolAuthority
  -> PermissionDecision
evalPermissionForAuthority mode rules tool args authority
  = evalPermissionForAuthorityAs mode rules tool tool args authority

evalPermissionForAuthorityAs
  :: PermissionMode
  -> [PermissionRule]
  -> Text
  -> Text
  -> Aeson.Value
  -> ToolAuthority
  -> PermissionDecision
evalPermissionForAuthorityAs mode rules canonical displayName args authority =
  evalPermissionForAuthorityPaths mode rules canonical displayName authority (maybeToList (extractPathArg args))

hardPolicyOverride :: PermissionMode -> ToolAuthority -> [FilePath] -> Maybe PermissionDecision
hardPolicyOverride ModeBypassPermissions _ _ = Just PermAllow
hardPolicyOverride _ AuthorityWorkspaceWrite paths
  | any isProtectedPath paths =
      Just (PermDeny ("Protected path: access denied to " <> maybe "" T.pack (listToMaybe paths)))
hardPolicyOverride ModePlan authority _
  | authority `notElem` [AuthorityRead, AuthorityInteraction] =
      Just (PermDeny "Plan mode is read-only. Tool execution denied.")
hardPolicyOverride _ _ _ = Nothing

matchRulesForPaths :: [PermissionRule] -> Text -> [FilePath] -> Maybe PermissionDecision
matchRulesForPaths rules canonical paths =
  getFirst (foldMap (First . matchOne) rules)
  where
    matchOne r = case paths of
      [] -> matchRule r canonical Nothing
      _  -> getFirst (foldMap (First . matchRule r canonical . Just) paths)

modeDefaultDecision :: PermissionMode -> ToolAuthority -> Text -> PermissionDecision
modeDefaultDecision mode authority displayName = case mode of
  ModeBypassPermissions -> PermAllow
  ModeDontAsk           -> PermAllow
  ModePlan              -> PermAllow
  ModeDefault ->
    allowOrAsk (`elem` [AuthorityRead, AuthorityInteraction]) "Tool execution requires approval: "
  ModeAcceptEdits ->
    allowOrAsk
      (`elem` [AuthorityRead, AuthorityWorkspaceWrite, AuthorityInteraction])
      "Command execution requires approval: "
  ModeAuto ->
    allowOrAsk (`elem` [AuthorityRead, AuthorityWorkspaceWrite]) "Auto mode requires approval for: "
  where
    allowOrAsk isAllowed prompt
      | isAllowed authority = PermAllow
      | otherwise           = PermAsk (prompt <> displayName)

-- | Evaluate a capability against all candidate path spellings (for example
-- both the caller's logical path and its workspace-relative canonical target).
evalPermissionForAuthorityPaths
  :: PermissionMode
  -> [PermissionRule]
  -> Text
  -> Text
  -> ToolAuthority
  -> [FilePath]
  -> PermissionDecision
evalPermissionForAuthorityPaths mode rules canonical displayName authority paths =
  fromMaybe (modeDefaultDecision mode authority displayName) $
    getFirst $
      First (hardPolicyOverride mode authority paths)
        <> First (matchRulesForPaths rules canonical paths)
