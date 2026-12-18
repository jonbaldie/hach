{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Tools
  ( -- * Tool Definitions
    allToolDefs
  , toolsForProfile
  , executeProfileTool
  , readFileToolDef
  , writeFileToolDef
  , replaceFileContentToolDef
  , editToolDef
  , runCommandToolDef
  , bashToolDef
  , listDirToolDef
  , findFilesToolDef
  , globToolDef
  , grepSearchToolDef
  , grepToolDef
  , webFetchToolDef
  , webSearchToolDef
  , agentToolDef
  , todoWriteToolDef
  , skillToolDef
  , enterPlanModeToolDef
  , exitPlanModeToolDef
  , enterWorktreeToolDef
  , exitWorktreeToolDef
  , listAgentsToolDef
  , sendMessageToolDef
  , pushNotificationToolDef
  , monitorToolDef
  , taskCreateToolDef
  , taskGetToolDef
  , taskListToolDef
  , taskUpdateToolDef
  , taskStopToolDef
  , askUserQuestionToolDef
  , endConversationToolDef
  , criticToolDef

    -- * Argument Parsing
  , ReadFileArgs(..)
  , WriteFileArgs(..)
  , ReplaceFileContentArgs(..)
  , EditArgs(..)
  , RunCommandArgs(..)
  , BashArgs(..)
  , ListDirArgs(..)
  , FindFilesArgs(..)
  , GlobArgs(..)
  , GrepSearchArgs(..)
  , GrepArgs(..)
  , WebFetchArgs(..)
  , WebSearchArgs(..)
  , AgentArgs(..)
  , TodoWriteArgs(..)
  , SkillToolArgs(..)
  , EnterWorktreeArgs(..)
  , SendMessageArgs(..)
  , PushNotificationArgs(..)
  , MonitorArgs(..)
  , TaskCreateArgs(..)
  , TaskGetArgs(..)
  , TaskUpdateArgs(..)
  , TaskStopArgs(..)
  , AskUserQuestionArgs(..)
  , CriticArgs(..)

    -- * Capability Registry
    , resolveTool
    , toolDefinitionForName
    , resolvedToolCanonicalName
    , resolvedToolAuthority
    , resolvedToolTarget
    , resolveToolIdentity
    , toolNameSpellings
    , toolTarget
    , executeResolvedTool

  , parseReadFileArgs
  , parseWriteFileArgs
  , parseReplaceFileContentArgs
  , parseEditArgs
  , parseRunCommandArgs
  , parseBashArgs
  , parseListDirArgs
  , parseFindFilesArgs
  , parseGlobArgs
  , parseGrepSearchArgs
  , parseGrepArgs
  , parseWebFetchArgs
  , parseWebSearchArgs
  , parseAgentArgs
  , parseTodoWriteArgs
  , parseSkillToolArgs
  , parseEnterWorktreeArgs
  , parseSendMessageArgs
  , parsePushNotificationArgs
  , parseMonitorArgs
  , parseTaskCreateArgs
  , parseTaskGetArgs
  , parseTaskUpdateArgs
  , parseTaskStopArgs
  , parseAskUserQuestionArgs
  , parseCriticArgs

    -- * Output Truncation
  , truncateToolOutput

    -- * Match Counting
  , countOccurrencesUpToTwo

    -- * Execution (IO)
  , executeCodingTool
  , executeReadFile
  , executeWriteFile
  , executeReplaceFileContent
  , executeRunCommand
  , runExecCommand
  , installForegroundSignalHandler
  , stopBackgroundTasks
  , executeListDir
  , executeFindFiles
  , matchPattern
  , executeGrepSearch
  , executeWebFetch
  , executeWebSearch
  , executeTodoWrite
  , executePushNotification
  , executeEnterWorktree
  , executeExitWorktree
  , executeSkill
  , executeTaskCreate
  , executeTaskGet
  , executeTaskList
  , executeTaskUpdate
  , executeTaskStop
  , executeMonitor
  , executeAskUserQuestion
  ) where

import Hach.Checklist (readChecklist, writeChecklist)
import Hach.Git (createWorktree, isWorktreeDirectory)
import Hach.Notifications (limitNotificationText, sendDesktopNotification)
import Hach.CredentialStore (reservedCredentialName, readContextBytes)
import Hach.Paths
  ( Workspace(..)
  , isProtectedPath
  , matchStarGlob
  , relativeToWorkspace
  , resolveWorkspacePath
  )
import Hach.ProcessGroup (installForegroundSignalHandler, withForegroundProcess)
import Hach.ShellOutput
  ( BoundedCapture
  , appendBoundedChunk
  , emptyBoundedCapture
  , finalizeBoundedCapture
  , formatCapturedShellResult
  , formatPartialOutput
  , needsCapturedShellSpill
  , shellCaptureHeadBytes
  , shellCaptureTailBytes
  , spillCapturedShellOutput
  )
import Hach.Skills (discoverSkills, expandSkillContent, skillContent, skillDisableModelInvocation)
import Hach.Tasks
  ( Task(..)
  , TaskStore
  , emptyTaskStore
  , createTask
  , createTaskWithId
  , getTask
  , listTasks
  , updateTask
  , formatTaskList
  , BackgroundRegistry
  , newBackgroundRegistry
  , spawnBackgroundProcess
  , getBackgroundOutput
  , stopBackgroundProcess
  , stopAllBackgroundProcesses
  )
import Hach.Types
import Hach.UserData (sessionStoreExclusion)
import Hach.Version (userAgent)
import Control.Applicative ((<|>))
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (unless, when, (>=>))
import Hach.Exception (trySync)
import Data.Aeson
  ( FromJSON(..), (.:), (.:?), (.!=), object, (.=)
  )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Data.Either (fromRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.IO.Unsafe (unsafePerformIO)
import Network.HTTP.Client (Request(..), Response(..), brReadSome, newManager, parseRequest, withResponse)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode, statusIsSuccessful)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , pathIsSymbolicLink
  )
import System.Exit (ExitCode(..))
import System.FilePath
  ( (</>)
  , isAbsolute
  , takeDirectory
  , takeFileName
  )
import System.IO (Handle, IOMode(ReadMode), SeekMode(AbsoluteSeek), hClose, hFlush, hIsEOF, hSeek, withBinaryFile)
import System.IO.Error (catchIOError, isResourceVanishedError)
import qualified System.Posix.Files as Posix
import System.Process (CreateProcess(..), StdStream(CreatePipe), proc, shell, waitForProcess)
import System.Timeout (timeout)

--------------------------------------------------------------------------------
-- Tool Definitions (Schemas)
--------------------------------------------------------------------------------

readFileToolDef :: ToolDef
readFileToolDef = ToolDef
  { toolName = "read_file"
  , toolDescription = "Read the UTF-8 text contents of a file in the workspace. If output is clipped, pass start_line and end_line together, using line numbers from grep search, to read just that window."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Path of the file to read" :: Text)
              ]
          , "start_line" .= object
              [ "type" .= ("integer" :: Text)
              , "minimum" .= (1 :: Int)
              , "description" .= ("First line to return (one-based, inclusive). Requires end_line." :: Text)
              ]
          , "end_line" .= object
              [ "type" .= ("integer" :: Text)
              , "minimum" .= (1 :: Int)
              , "description" .= ("Last line to return (one-based, inclusive). Requires start_line." :: Text)
              ]
          ]
      , "required" .= (["path"] :: [Text])
      ]
  }

writeFileToolDef :: ToolDef
writeFileToolDef = ToolDef
  { toolName = "write_file"
  , toolDescription = "Write or overwrite a file in the workspace with UTF-8 text content."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Path of the file to write" :: Text)
              ]
          , "content" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Full content to write into the file" :: Text)
              ]
          ]
      , "required" .= (["path", "content"] :: [Text])
      ]
  }

replaceFileContentToolDef :: ToolDef
replaceFileContentToolDef = ToolDef
  { toolName = "replace_file_content"
  , toolDescription = "Replace a unique contiguous block of text in a file with new content. Fails if the target content does not match uniquely."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Path of the file to modify" :: Text)
              ]
          , "old_content" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Exact contiguous text block to replace" :: Text)
              ]
          , "new_content" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Replacement text" :: Text)
              ]
          ]
      , "required" .= (["path", "old_content", "new_content"] :: [Text])
      ]
  }

-- Sessions saved before spill files were labelled still receive current tool definitions.
shellLogGuidance :: Text
shellLogGuidance = " Saved logs may expire."

runCommandToolDef :: ToolDef
runCommandToolDef = ToolDef
  { toolName = "run_command"
  , toolDescription = "Execute a shell command inside the workspace directory, capturing stdout, stderr, and exit code." <> shellLogGuidance
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "command" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("The shell command to execute" :: Text)
              ]
          , "timeout" .= object
              [ "type" .= ("integer" :: Text)
              , "description" .= ("Optional timeout in seconds" :: Text)
              ]
          ]
      , "required" .= (["command"] :: [Text])
      ]
  }

listDirToolDef :: ToolDef
listDirToolDef = ToolDef
  { toolName = "list_dir"
  , toolDescription = "List files and subdirectories within a given path (defaults to current directory '.')."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Directory path to inspect (defaults to '.')" :: Text)
              ]
          ]
      ]
  }

findFilesToolDef :: ToolDef
findFilesToolDef = ToolDef
  { toolName = "find_files"
  , toolDescription = "Search for files within a directory matching a pattern or substring. Automatically ignores .git, dist-newstyle, and .env."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "pattern" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("File name pattern or substring (e.g. '*.hs', 'Spec.hs', 'README')" :: Text)
              ]
          , "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Directory to search (defaults to '.')" :: Text)
              ]
          ]
      , "required" .= (["pattern"] :: [Text])
      ]
  }

grepSearchToolDef :: ToolDef
grepSearchToolDef = ToolDef
  { toolName = "grep_search"
  , toolDescription = "Search file contents for an exact text pattern. Returns matching file paths, line numbers, and line contents."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "query" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Text pattern to search for" :: Text)
              ]
          , "path" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Directory or file to search (defaults to '.')" :: Text)
              ]
          , "case_sensitive" .= object
              [ "type" .= ("boolean" :: Text)
              , "description" .= ("Whether search is case-sensitive (defaults to true)" :: Text)
              ]
          ]
      , "required" .= (["query"] :: [Text])
      ]
  }

editToolDef :: ToolDef
editToolDef = ToolDef
  { toolName = "Edit"
  , toolDescription = "Replace a unique contiguous block of text in a file with new content."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "path" .= object [ "type" .= ("string" :: Text), "description" .= ("Path of file" :: Text) ]
          , "old_content" .= object [ "type" .= ("string" :: Text), "description" .= ("Exact text to replace" :: Text) ]
          , "new_content" .= object [ "type" .= ("string" :: Text), "description" .= ("Replacement text" :: Text) ]
          ]
      , "required" .= (["path", "old_content", "new_content"] :: [Text])
      ]
  }

bashToolDef :: ToolDef
bashToolDef = ToolDef
  { toolName = "Bash"
  , toolDescription = "Execute a shell command inside the workspace directory." <> shellLogGuidance
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "command" .= object [ "type" .= ("string" :: Text), "description" .= ("Shell command" :: Text) ]
          , "timeout" .= object [ "type" .= ("integer" :: Text), "description" .= ("Timeout in seconds" :: Text) ]
          ]
      , "required" .= (["command"] :: [Text])
      ]
  }

globToolDef :: ToolDef
globToolDef = ToolDef
  { toolName = "Glob"
  , toolDescription = "Fast file pattern matching across the workspace directory."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "pattern" .= object [ "type" .= ("string" :: Text), "description" .= ("File glob pattern" :: Text) ]
          , "path" .= object [ "type" .= ("string" :: Text), "description" .= ("Directory to search" :: Text) ]
          ]
      , "required" .= (["pattern"] :: [Text])
      ]
  }

grepToolDef :: ToolDef
grepToolDef = ToolDef
  { toolName = "Grep"
  , toolDescription = "Search file contents for a literal substring."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "query" .= object [ "type" .= ("string" :: Text), "description" .= ("Literal substring to search for" :: Text) ]
          , "path" .= object [ "type" .= ("string" :: Text), "description" .= ("Search directory or file" :: Text) ]
          , "case_sensitive" .= object [ "type" .= ("boolean" :: Text), "description" .= ("Case sensitivity" :: Text) ]
          ]
      , "required" .= (["query"] :: [Text])
      ]
  }

webFetchToolDef :: ToolDef
webFetchToolDef = ToolDef
  { toolName = "WebFetch"
  , toolDescription = "Fetch web page content via HTTP/HTTPS GET."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "url" .= object [ "type" .= ("string" :: Text), "description" .= ("URL to fetch" :: Text) ]
          ]
      , "required" .= (["url"] :: [Text])
      ]
  }

webSearchToolDef :: ToolDef
webSearchToolDef = ToolDef
  { toolName = "WebSearch"
  , toolDescription = "Perform a web search query."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "query" .= object [ "type" .= ("string" :: Text), "description" .= ("Search query" :: Text) ]
          ]
      , "required" .= (["query"] :: [Text])
      ]
  }

agentToolDef :: ToolDef
agentToolDef = ToolDef
  { toolName = "Agent"
  , toolDescription = "Spawn a delegated subagent with custom prompt and role."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "name" .= object [ "type" .= ("string" :: Text), "description" .= ("Agent persona or name" :: Text) ]
          , "prompt" .= object [ "type" .= ("string" :: Text), "description" .= ("Task prompt for subagent" :: Text) ]
          ]
      , "required" .= (["name", "prompt"] :: [Text])
      ]
  }

todoWriteToolDef :: ToolDef
todoWriteToolDef = ToolDef
  { toolName = "TodoWrite"
  , toolDescription = "Save and track the active todo checklist."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "tasks" .= object [ "type" .= ("array" :: Text), "description" .= ("List of todo items" :: Text) ]
          ]
      , "required" .= (["tasks"] :: [Text])
      ]
  }

skillToolDef :: ToolDef
skillToolDef = ToolDef
  { toolName = "Skill"
  , toolDescription = "Invoke a discovered skill by name with arguments."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "name" .= object [ "type" .= ("string" :: Text), "description" .= ("Skill name" :: Text) ]
          , "args" .= object [ "type" .= ("string" :: Text), "description" .= ("Arguments string" :: Text) ]
          ]
      , "required" .= (["name"] :: [Text])
      ]
  }

enterPlanModeToolDef :: ToolDef
enterPlanModeToolDef = ToolDef
  { toolName = "EnterPlanMode"
  , toolDescription = "Enter read-only planning mode."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

exitPlanModeToolDef :: ToolDef
exitPlanModeToolDef = ToolDef
  { toolName = "ExitPlanMode"
  , toolDescription = "Exit planning mode back to normal execution."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

enterWorktreeToolDef :: ToolDef
enterWorktreeToolDef = ToolDef
  { toolName = "EnterWorktree"
  , toolDescription = "Switch workspace into an isolated git worktree."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "name" .= object [ "type" .= ("string" :: Text), "description" .= ("Worktree branch name" :: Text) ]
          ]
      , "required" .= (["name"] :: [Text])
      ]
  }

exitWorktreeToolDef :: ToolDef
exitWorktreeToolDef = ToolDef
  { toolName = "ExitWorktree"
  , toolDescription = "Exit worktree and restore workspace root."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

listAgentsToolDef :: ToolDef
listAgentsToolDef = ToolDef
  { toolName = "ListAgents"
  , toolDescription = "List available and running agents."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

sendMessageToolDef :: ToolDef
sendMessageToolDef = ToolDef
  { toolName = "SendMessage"
  , toolDescription = "Send a message to another agent by ID."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "agent_id" .= object [ "type" .= ("string" :: Text), "description" .= ("Recipient agent ID" :: Text) ]
          , "message" .= object [ "type" .= ("string" :: Text), "description" .= ("Message content" :: Text) ]
          ]
      , "required" .= (["agent_id", "message"] :: [Text])
      ]
  }

pushNotificationToolDef :: ToolDef
pushNotificationToolDef = ToolDef
  { toolName = "PushNotification"
  , toolDescription = "Dispatch a desktop notification to the user."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "title" .= object [ "type" .= ("string" :: Text), "description" .= ("Notification title" :: Text) ]
          , "message" .= object [ "type" .= ("string" :: Text), "description" .= ("Notification message body" :: Text) ]
          ]
      , "required" .= (["message"] :: [Text])
      ]
  }

monitorToolDef :: ToolDef
monitorToolDef = ToolDef
  { toolName = "Monitor"
  , toolDescription = "Check output and status of a running task."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "task_id" .= object [ "type" .= ("string" :: Text), "description" .= ("Task ID to monitor" :: Text) ]
          ]
      , "required" .= (["task_id"] :: [Text])
      ]
  }

taskCreateToolDef :: ToolDef
taskCreateToolDef = ToolDef
  { toolName = "TaskCreate"
  , toolDescription = "Create a background task or track an item."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "name" .= object [ "type" .= ("string" :: Text), "description" .= ("Task name" :: Text) ]
          , "command" .= object [ "type" .= ("string" :: Text), "description" .= ("Shell command to run" :: Text) ]
          ]
      , "required" .= (["name"] :: [Text])
      ]
  }

taskGetToolDef :: ToolDef
taskGetToolDef = ToolDef
  { toolName = "TaskGet"
  , toolDescription = "Retrieve task details by ID."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "task_id" .= object [ "type" .= ("string" :: Text), "description" .= ("Task ID" :: Text) ]
          ]
      , "required" .= (["task_id"] :: [Text])
      ]
  }

taskListToolDef :: ToolDef
taskListToolDef = ToolDef
  { toolName = "TaskList"
  , toolDescription = "List the workspace checklist and tracked background tasks in separate sections."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

taskUpdateToolDef :: ToolDef
taskUpdateToolDef = ToolDef
  { toolName = "TaskUpdate"
  , toolDescription = "Update a task's status."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "task_id" .= object [ "type" .= ("string" :: Text), "description" .= ("Task ID" :: Text) ]
          , "status" .= object [ "type" .= ("string" :: Text), "description" .= ("Status (pending, in_progress, completed, failed)" :: Text) ]
          ]
      , "required" .= (["task_id", "status"] :: [Text])
      ]
  }

taskStopToolDef :: ToolDef
taskStopToolDef = ToolDef
  { toolName = "TaskStop"
  , toolDescription = "Stop a running background task."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "task_id" .= object [ "type" .= ("string" :: Text), "description" .= ("Task ID to stop" :: Text) ]
          ]
      , "required" .= (["task_id"] :: [Text])
      ]
  }

askUserQuestionToolDef :: ToolDef
askUserQuestionToolDef = ToolDef
  { toolName = "AskUserQuestion"
  , toolDescription = "Ask the user a structured question with optional choices."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "question" .= object [ "type" .= ("string" :: Text), "description" .= ("Question prompt" :: Text) ]
          , "options" .= object [ "type" .= ("array" :: Text), "description" .= ("Selectable options" :: Text) ]
          ]
      , "required" .= (["question"] :: [Text])
      ]
  }

endConversationToolDef :: ToolDef
endConversationToolDef = ToolDef
  { toolName = "EndConversation"
  , toolDescription = "End the active conversation."
  , toolParameters = object [ "type" .= ("object" :: Text), "properties" .= object [] ]
  }

criticToolDef :: ToolDef
criticToolDef = ToolDef
  { toolName = "critic"
  , toolDescription = "Consult an independent single-shot Critic over the current session transcript for devil's-advocate feedback on claims, assumptions, edge cases, and gaps."
  , toolParameters = object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ "focus" .= object
              [ "type" .= ("string" :: Text)
              , "description" .= ("Optional area or question for the Critic to scrutinize" :: Text)
              ]
          ]
      ]
  }

toolsForProfile :: ToolProfile -> [ToolDef]
toolsForProfile StandardTools = allToolDefs
toolsForProfile Slimline = [ToolDef "bash" ("Workspace Bash." <> shellLogGuidance) $ object
  [ "type" .= ("object" :: Text)
  , "properties" .= object ["command" .= object ["type" .= ("string" :: Text)]]
  , "required" .= (["command"] :: [Text])
  ]]

-- | Standard set of coding tools exposed to the agent.
allToolDefs :: [ToolDef]
allToolDefs = filter ((`elem` codingToolNames) . toolName) definitions ++ filter ((`notElem` codingToolNames) . toolName) definitions
  where
    codingToolNames = ["read_file", "write_file", "replace_file_content", "run_command", "list_dir", "find_files", "grep_search"]
    definitions = concatMap toolDefinitions toolRegistry

--------------------------------------------------------------------------------
-- Argument Types & Parsers
--------------------------------------------------------------------------------

newtype ReadFileArgs = ReadFileArgs { readFilePath :: FilePath }
  deriving (Show, Eq)

instance FromJSON ReadFileArgs where
  parseJSON = Aeson.withObject "ReadFileArgs" $ \o ->
    ReadFileArgs <$> o .: "path"

data ReadWindowArgs = ReadWindowArgs ReadFileArgs (Maybe (Int, Int))

instance FromJSON ReadWindowArgs where
  parseJSON value = do
    file <- parseJSON value
    flip (Aeson.withObject "ReadWindowArgs") value $ \o -> do
      start <- o .:? "start_line"
      end <- o .:? "end_line"
      ReadWindowArgs file <$> case (start, end) of
        (Nothing, Nothing) -> pure Nothing
        (Just s, Just e)
          | s < 1 || e < 1 -> fail "start_line and end_line must be at least 1"
          | e < s -> fail "end_line must not be less than start_line"
          | otherwise -> pure (Just (s, e))
        _ -> fail "start_line and end_line must be provided together"

data WriteFileArgs = WriteFileArgs
  { writeFilePath    :: !FilePath
  , writeFileContent :: !Text
  } deriving (Show, Eq)

instance FromJSON WriteFileArgs where
  parseJSON = Aeson.withObject "WriteFileArgs" $ \o ->
    WriteFileArgs <$> o .: "path" <*> o .: "content"

data ReplaceFileContentArgs = ReplaceFileContentArgs
  { replacePath       :: !FilePath
  , replaceOldContent :: !Text
  , replaceNewContent :: !Text
  } deriving (Show, Eq)

instance FromJSON ReplaceFileContentArgs where
  parseJSON = Aeson.withObject "ReplaceFileContentArgs" $ \o ->
    ReplaceFileContentArgs <$> o .: "path" <*> o .: "old_content" <*> o .: "new_content"

data RunCommandArgs = RunCommandArgs
  { runCommandCmd     :: !Text
  , runCommandTimeout :: !(Maybe Int)
  } deriving (Show, Eq)

instance FromJSON RunCommandArgs where
  parseJSON = Aeson.withObject "RunCommandArgs" $ \o ->
    RunCommandArgs <$> o .: "command" <*> o .:? "timeout"

newtype ListDirArgs = ListDirArgs { listDirPath :: FilePath }
  deriving (Show, Eq)

instance FromJSON ListDirArgs where
  parseJSON = Aeson.withObject "ListDirArgs" $ \o ->
    ListDirArgs <$> o .:? "path" .!= "."

data FindFilesArgs = FindFilesArgs
  { findPattern :: !Text
  , findPath    :: !FilePath
  } deriving (Show, Eq)

instance FromJSON FindFilesArgs where
  parseJSON = Aeson.withObject "FindFilesArgs" $ \o ->
    FindFilesArgs <$> o .: "pattern" <*> o .:? "path" .!= "."

data GrepSearchArgs = GrepSearchArgs
  { grepQuery         :: !Text
  , grepPath          :: !FilePath
  , grepCaseSensitive :: !Bool
  } deriving (Show, Eq)

instance FromJSON GrepSearchArgs where
  parseJSON = Aeson.withObject "GrepSearchArgs" $ \o ->
    GrepSearchArgs <$> o .: "query" <*> o .:? "path" .!= "." <*> o .:? "case_sensitive" .!= True

parseArgsWith :: (FromJSON a) => ToolCall -> Either String a
parseArgsWith tc = do
  val <- parseCallArgs tc
  AesonTypes.parseEither parseJSON val

parseReadFileArgs :: ToolCall -> Either String ReadFileArgs
parseReadFileArgs = parseArgsWith

parseWriteFileArgs :: ToolCall -> Either String WriteFileArgs
parseWriteFileArgs = parseArgsWith

parseReplaceFileContentArgs :: ToolCall -> Either String ReplaceFileContentArgs
parseReplaceFileContentArgs = parseArgsWith

parseRunCommandArgs :: ToolCall -> Either String RunCommandArgs
parseRunCommandArgs = parseArgsWith

parseListDirArgs :: ToolCall -> Either String ListDirArgs
parseListDirArgs = parseArgsWith

parseFindFilesArgs :: ToolCall -> Either String FindFilesArgs
parseFindFilesArgs = parseArgsWith

parseGrepSearchArgs :: ToolCall -> Either String GrepSearchArgs
parseGrepSearchArgs = parseArgsWith

data EditArgs = EditArgs
  { editPath       :: !FilePath
  , editOldContent :: !Text
  , editNewContent :: !Text
  } deriving (Show, Eq)

instance FromJSON EditArgs where
  parseJSON = Aeson.withObject "EditArgs" $ \o -> do
    editPath <- o .: "path"
    editOldContent <- o .: "old_content" <|> o .: "oldText" <|> o .: "old_string"
    editNewContent <- o .: "new_content" <|> o .: "newText" <|> o .: "new_string"
    pure EditArgs{..}

data BashArgs = BashArgs
  { bashCommand :: !Text
  , bashTimeout :: !(Maybe Int)
  } deriving (Show, Eq)

instance FromJSON BashArgs where
  parseJSON = Aeson.withObject "BashArgs" $ \o -> do
    bashCommand <- o .: "command"
    bashTimeout <- o .:? "timeout"
    pure BashArgs{..}

data GlobArgs = GlobArgs
  { globPattern :: !Text
  , globPath    :: !FilePath
  } deriving (Show, Eq)

instance FromJSON GlobArgs where
  parseJSON = Aeson.withObject "GlobArgs" $ \o -> do
    globPattern <- o .: "pattern"
    globPath <- o .:? "path" .!= "."
    pure GlobArgs{..}

data GrepArgs = GrepArgs
  { grepQueryText        :: !Text
  , grepPathText         :: !FilePath
  , grepArgCaseSensitive :: !Bool
  } deriving (Show, Eq)

instance FromJSON GrepArgs where
  parseJSON = Aeson.withObject "GrepArgs" $ \o -> do
    grepQueryText <- o .: "query" <|> o .: "pattern"
    grepPathText <- o .:? "path" .!= "."
    grepArgCaseSensitive <- o .:? "case_sensitive" .!= True
    pure GrepArgs{..}

newtype WebFetchArgs = WebFetchArgs { webFetchUrl :: Text }
  deriving (Show, Eq)

instance FromJSON WebFetchArgs where
  parseJSON = Aeson.withObject "WebFetchArgs" $ \o ->
    WebFetchArgs <$> o .: "url"

newtype WebSearchArgs = WebSearchArgs { webSearchQuery :: Text }
  deriving (Show, Eq)

instance FromJSON WebSearchArgs where
  parseJSON = Aeson.withObject "WebSearchArgs" $ \o ->
    WebSearchArgs <$> o .: "query"

data AgentArgs = AgentArgs
  { agentArgName   :: !Text
  , agentArgPrompt :: !Text
  } deriving (Show, Eq)

instance FromJSON AgentArgs where
  parseJSON = Aeson.withObject "AgentArgs" $ \o -> do
    agentArgName <- o .: "name"
    agentArgPrompt <- o .: "prompt"
    pure AgentArgs{..}

newtype TodoWriteArgs = TodoWriteArgs { todoTasks :: [Text] }
  deriving (Show, Eq)

instance FromJSON TodoWriteArgs where
  parseJSON = Aeson.withObject "TodoWriteArgs" $ \o ->
    TodoWriteArgs <$> o .: "tasks"

data SkillToolArgs = SkillToolArgs
  { skillToolName :: !Text
  , skillToolArgs :: !(Maybe Text)
  } deriving (Show, Eq)

instance FromJSON SkillToolArgs where
  parseJSON = Aeson.withObject "SkillToolArgs" $ \o -> do
    skillToolName <- o .: "name"
    skillToolArgs <- o .:? "args" <|> o .:? "arguments"
    pure SkillToolArgs{..}

newtype EnterWorktreeArgs = EnterWorktreeArgs { worktreeName :: Text }
  deriving (Show, Eq)

instance FromJSON EnterWorktreeArgs where
  parseJSON = Aeson.withObject "EnterWorktreeArgs" $ \o ->
    EnterWorktreeArgs <$> o .: "name"

data SendMessageArgs = SendMessageArgs
  { sendMsgRecipient :: !AgentId
  , sendMsgContent   :: !Text
  } deriving (Show, Eq)

instance FromJSON SendMessageArgs where
  parseJSON = Aeson.withObject "SendMessageArgs" $ \o -> do
    sendMsgRecipient <- o .: "agent_id"
    sendMsgContent <- o .: "message"
    pure SendMessageArgs{..}

data PushNotificationArgs = PushNotificationArgs
  { pushTitle   :: !Text
  , pushMessage :: !Text
  } deriving (Show, Eq)

instance FromJSON PushNotificationArgs where
  parseJSON = Aeson.withObject "PushNotificationArgs" $ \o -> do
    pushTitle <- o .:? "title" .!= "Agent Notification"
    pushMessage <- o .: "message"
    pure PushNotificationArgs{..}

newtype MonitorArgs = MonitorArgs { monitorTaskId :: TaskId }
  deriving (Show, Eq)

instance FromJSON MonitorArgs where
  parseJSON = Aeson.withObject "MonitorArgs" $ \o ->
    MonitorArgs <$> o .: "task_id"

data TaskCreateArgs = TaskCreateArgs
  { taskCreateName    :: !Text
  , taskCreateCommand :: !(Maybe Text)
  } deriving (Show, Eq)

instance FromJSON TaskCreateArgs where
  parseJSON = Aeson.withObject "TaskCreateArgs" $ \o -> do
    taskCreateName <- o .: "name"
    taskCreateCommand <- o .:? "command"
    pure TaskCreateArgs{..}

newtype TaskGetArgs = TaskGetArgs { taskGetId :: TaskId }
  deriving (Show, Eq)

instance FromJSON TaskGetArgs where
  parseJSON = Aeson.withObject "TaskGetArgs" $ \o ->
    TaskGetArgs <$> o .: "task_id"

data TaskUpdateArgs = TaskUpdateArgs
  { taskUpdateId     :: !TaskId
  , taskUpdateStatus :: !Text
  } deriving (Show, Eq)

instance FromJSON TaskUpdateArgs where
  parseJSON = Aeson.withObject "TaskUpdateArgs" $ \o -> do
    taskUpdateId <- o .: "task_id"
    taskUpdateStatus <- o .: "status"
    pure TaskUpdateArgs{..}

newtype TaskStopArgs = TaskStopArgs { taskStopId :: TaskId }
  deriving (Show, Eq)

instance FromJSON TaskStopArgs where
  parseJSON = Aeson.withObject "TaskStopArgs" $ \o ->
    TaskStopArgs <$> o .: "task_id"

data AskUserQuestionArgs = AskUserQuestionArgs
  { askQuestionText    :: !Text
  , askQuestionOptions :: ![Text]
  } deriving (Show, Eq)

instance FromJSON AskUserQuestionArgs where
  parseJSON = Aeson.withObject "AskUserQuestionArgs" $ \o -> do
    askQuestionText <- o .: "question"
    askQuestionOptions <- o .:? "options" .!= []
    pure AskUserQuestionArgs{..}

newtype CriticArgs = CriticArgs { criticFocus :: Maybe Text }
  deriving (Show, Eq)

instance FromJSON CriticArgs where
  parseJSON = Aeson.withObject "CriticArgs" $ \o ->
    CriticArgs <$> o .:? "focus"

parseEditArgs :: ToolCall -> Either String EditArgs
parseEditArgs = parseArgsWith

parseBashArgs :: ToolCall -> Either String BashArgs
parseBashArgs = parseArgsWith

parseGlobArgs :: ToolCall -> Either String GlobArgs
parseGlobArgs = parseArgsWith

parseGrepArgs :: ToolCall -> Either String GrepArgs
parseGrepArgs = parseArgsWith

parseWebFetchArgs :: ToolCall -> Either String WebFetchArgs
parseWebFetchArgs = parseArgsWith

parseWebSearchArgs :: ToolCall -> Either String WebSearchArgs
parseWebSearchArgs = parseArgsWith

parseAgentArgs :: ToolCall -> Either String AgentArgs
parseAgentArgs = parseArgsWith

parseTodoWriteArgs :: ToolCall -> Either String TodoWriteArgs
parseTodoWriteArgs = parseArgsWith

parseSkillToolArgs :: ToolCall -> Either String SkillToolArgs
parseSkillToolArgs = parseArgsWith

parseEnterWorktreeArgs :: ToolCall -> Either String EnterWorktreeArgs
parseEnterWorktreeArgs = parseArgsWith

parseSendMessageArgs :: ToolCall -> Either String SendMessageArgs
parseSendMessageArgs = parseArgsWith

parsePushNotificationArgs :: ToolCall -> Either String PushNotificationArgs
parsePushNotificationArgs = parseArgsWith

parseMonitorArgs :: ToolCall -> Either String MonitorArgs
parseMonitorArgs = parseArgsWith

parseTaskCreateArgs :: ToolCall -> Either String TaskCreateArgs
parseTaskCreateArgs = parseArgsWith

parseTaskGetArgs :: ToolCall -> Either String TaskGetArgs
parseTaskGetArgs = parseArgsWith

parseTaskUpdateArgs :: ToolCall -> Either String TaskUpdateArgs
parseTaskUpdateArgs = parseArgsWith

parseTaskStopArgs :: ToolCall -> Either String TaskStopArgs
parseTaskStopArgs = parseArgsWith

parseAskUserQuestionArgs :: ToolCall -> Either String AskUserQuestionArgs
parseAskUserQuestionArgs = parseArgsWith

parseCriticArgs :: ToolCall -> Either String CriticArgs
parseCriticArgs = parseArgsWith

--------------------------------------------------------------------------------
-- Unified Tool Capability Registry
--------------------------------------------------------------------------------

data ToolRegistration = ToolRegistration
  { toolCanonicalName :: !Text
  , toolAliases :: ![Text]
  , toolAuthority :: !ToolAuthority
  , toolDefinitions :: ![ToolDef]
  , toolResolve :: ToolCall -> Either Text (ToolAuthority, Maybe Text)
  , toolPartialTarget :: ToolCall -> Maybe Text
  , toolExecute :: Workspace -> ToolCall -> IO ToolResult
  }

data ResolvedTool = ResolvedTool
  { resolvedToolCanonicalName :: !Text
  , resolvedToolAuthority :: !ToolAuthority
  , resolvedToolTarget :: !(Maybe Text)
  , resolvedToolExecute :: Workspace -> ToolCall -> IO ToolResult
  }

-- | The sole registration point for supported tool definitions, aliases,
-- authority, target text, validation, and executor selection.
toolRegistry :: [ToolRegistration]
toolRegistry =
  [ registration "read_file" ["read_file"] AuthorityRead [readFileToolDef] (target parseReadFileArgs (T.pack . readFilePath)) noTarget (run parseArgsWith executeReadWindow)
  , registration "write_file" ["write_file"] AuthorityWorkspaceWrite [writeFileToolDef] (target parseWriteFileArgs (T.pack . writeFilePath)) pathTarget (run parseWriteFileArgs executeWriteFile)
  , registration "replace_file_content" ["replace_file_content", "Edit", "edit"] AuthorityWorkspaceWrite [replaceFileContentToolDef, editToolDef] (target parseEditArgs (T.pack . editPath)) pathTarget (run parseEditArgs (\ws args -> executeReplaceFileContent ws (ReplaceFileContentArgs (editPath args) (editOldContent args) (editNewContent args))))
  , registration "run_command" ["run_command", "Bash", "bash"] AuthorityCommand [runCommandToolDef, bashToolDef] (target parseRunCommandArgs runCommandCmd) noTarget (run parseRunCommandArgs (executeRunCommand . wsRoot))
  , registration "list_dir" ["list_dir", "ListDir", "listdir"] AuthorityRead [listDirToolDef] (target parseListDirArgs (T.pack . listDirPath)) noTarget (run parseListDirArgs executeListDir)
  , registration "find_files" ["find_files", "Glob", "glob"] AuthorityRead [findFilesToolDef, globToolDef] (target parseGlobArgs globPattern) noTarget (run parseGlobArgs (\ws args -> executeFindFiles ws (FindFilesArgs (globPattern args) (globPath args))))
  , registration "grep_search" ["grep_search", "Grep", "grep"] AuthorityRead [grepSearchToolDef, grepToolDef] (target parseGrepArgs grepQueryText) noTarget (run parseGrepArgs (\ws args -> executeGrepSearch ws (GrepSearchArgs (grepQueryText args) (grepPathText args) (grepArgCaseSensitive args))))
  , registration "WebFetch" ["WebFetch", "web_fetch", "webfetch"] AuthorityRead [webFetchToolDef] (target parseWebFetchArgs webFetchUrl) noTarget (run parseWebFetchArgs (\_ -> executeWebFetch))
  , registration "WebSearch" ["WebSearch", "web_search", "websearch"] AuthorityRead [webSearchToolDef] (target parseWebSearchArgs webSearchQuery) noTarget (run parseWebSearchArgs (\_ -> executeWebSearch))
  , registration "Agent" ["Agent", "agent"] AuthorityInteraction [agentToolDef] (target parseAgentArgs agentArgName) noTarget (\_ _ -> subagentsUnavailable)
  , registration "TodoWrite" ["TodoWrite", "todo_write", "todowrite"] AuthorityWorkspaceWrite [todoWriteToolDef] (noArgs parseTodoWriteArgs) noTarget (run parseTodoWriteArgs (executeTodoWrite . wsRoot))
  , registration "Skill" ["Skill", "skill"] AuthorityCommand [skillToolDef] (target parseSkillToolArgs skillToolName) noTarget (run parseSkillToolArgs (executeSkill . wsRoot))
  , registration "ListAgents" ["ListAgents", "list_agents", "listagents"] AuthorityRead [listAgentsToolDef] (noArgs (const (Right ()))) noTarget (\_ _ -> subagentsUnavailable)
  , registration "SendMessage" ["SendMessage", "send_message"] AuthorityInteraction [sendMessageToolDef] (target parseSendMessageArgs (unAgentId . sendMsgRecipient)) noTarget (\_ _ -> subagentsUnavailable)
  , registration "AskUserQuestion" ["AskUserQuestion", "ask_user_question"] AuthorityInteraction [askUserQuestionToolDef] (target parseAskUserQuestionArgs askQuestionText) noTarget (run parseAskUserQuestionArgs (\_ -> executeAskUserQuestion))
  , registration "PushNotification" ["PushNotification", "push_notification"] AuthorityInteraction [pushNotificationToolDef] (target parsePushNotificationArgs pushMessage) noTarget (run parsePushNotificationArgs (\_ -> executePushNotification))
  , registration "Monitor" ["Monitor", "monitor"] AuthorityRead [monitorToolDef] (target parseMonitorArgs (unTaskId . monitorTaskId)) noTarget (run parseMonitorArgs (\_ -> executeMonitor))
  , ToolRegistration "TaskCreate" ["TaskCreate", "task_create", "taskcreate"] AuthorityWorkspaceWrite [taskCreateToolDef] taskCreateTarget noTarget (run parseTaskCreateArgs (executeTaskCreate . wsRoot))
  , registration "TaskGet" ["TaskGet", "task_get", "taskget"] AuthorityRead [taskGetToolDef] (target parseTaskGetArgs (unTaskId . taskGetId)) noTarget (run parseTaskGetArgs (\_ -> executeTaskGet))
  , registration "TaskList" ["TaskList", "task_list", "tasklist"] AuthorityRead [taskListToolDef] (noArgs (const (Right ()))) noTarget (\ws _ -> executeTaskList (wsRoot ws))
  , registration "TaskUpdate" ["TaskUpdate", "task_update", "taskupdate"] AuthorityWorkspaceWrite [taskUpdateToolDef] (target parseTaskUpdateArgs (unTaskId . taskUpdateId)) noTarget (run parseTaskUpdateArgs (\_ -> executeTaskUpdate))
  , registration "TaskStop" ["TaskStop", "task_stop", "taskstop"] AuthorityCommand [taskStopToolDef] (target parseTaskStopArgs (unTaskId . taskStopId)) noTarget (run parseTaskStopArgs (\_ -> executeTaskStop))
  , registration "EnterWorktree" ["EnterWorktree", "enter_worktree", "enterworktree"] AuthorityCommand [enterWorktreeToolDef] (target parseEnterWorktreeArgs worktreeName) noTarget (run parseEnterWorktreeArgs (executeEnterWorktree . wsRoot))
  , registration "ExitWorktree" ["ExitWorktree", "exit_worktree", "exitworktree"] AuthorityCommand [exitWorktreeToolDef] (noArgs (const (Right ()))) noTarget (\ws _ -> executeExitWorktree (wsRoot ws))
  , registration "EnterPlanMode" ["EnterPlanMode", "enter_plan_mode"] AuthorityInteraction [enterPlanModeToolDef] (noArgs (const (Right ()))) noTarget (const (const (pure (ToolSuccess "Entered plan mode. The agent is now in read-only planning mode."))))
  , registration "ExitPlanMode" ["ExitPlanMode", "exit_plan_mode"] AuthorityInteraction [exitPlanModeToolDef] (noArgs (const (Right ()))) noTarget (const (const (pure (ToolSuccess "Exited plan mode."))))
  , registration "EndConversation" ["EndConversation", "end_conversation"] AuthorityInteraction [endConversationToolDef] (noArgs (const (Right ()))) noTarget (\_ _ -> pure (ToolError "Ending the conversation via this tool is not implemented."))
  , registration "critic" ["critic"] AuthorityRead [criticToolDef] (optionalTarget parseCriticArgs criticFocus) noTarget (\_ _ -> pure (ToolError "critic tool requires an active session transcript."))
  ]
  where
    subagentsUnavailable = pure (ToolError "Subagents are not implemented.")
    registration canonical aliases authority definitions resolver partial executor =
      ToolRegistration canonical aliases authority definitions (fmap ((,) authority) . resolver) partial executor
    target parser get call = fmap (Just . get) (parsed parser call)
    optionalTarget parser get call = fmap (get >=> nonBlankTarget) (parsed parser call)
    nonBlankTarget t = let stripped = T.strip t in if T.null stripped then Nothing else Just stripped
    noArgs parser call = case parser call of
      Right _ -> case parseCallArgs call of
        Right (Aeson.Object _) -> Right Nothing
        Right _ -> Left "expected an object"
        Left err -> Left (T.pack err)
      Left err -> Left (T.pack err)
    taskCreateTarget call = do
      args <- parsed parseTaskCreateArgs call
      let authority = case taskCreateCommand args of
            Just command | not (T.null (T.strip command)) -> AuthorityCommand
            _ -> AuthorityWorkspaceWrite
      pure (authority, Just (taskCreateName args))
    parsed parser call = either (Left . T.pack) Right (parser call)
    noTarget _ = Nothing
    pathTarget call = do
      Aeson.Object argsObject <- either (const Nothing) Just (parseCallArgs call)
      AesonTypes.parseMaybe (.: "path") argsObject
    run parser action ws call = case parser call of
      Left err -> pure (ToolError (T.pack err))
      Right args -> action ws args

resolveTool :: ToolCall -> Maybe (Either Text ResolvedTool)
resolveTool call = do
  ToolRegistration{..} <- findToolRegistration (functionName call)
  pure $ case toolResolve call of
    Left err -> Left ("Failed to parse " <> toolCanonicalName <> " args: " <> err)
    Right (authority, target) -> Right (ResolvedTool toolCanonicalName authority target toolExecute)

-- | Identify a registered tool without validating its call arguments. This is
-- used by permission policy, which must classify malformed calls before they
-- reach execution.
resolveToolIdentity :: Text -> Maybe (Text, ToolAuthority)
resolveToolIdentity name = do
  ToolRegistration{..} <- findToolRegistration name
  pure (toolCanonicalName, toolAuthority)

-- | Every name one registered tool answers to: its canonical name plus each
-- alias the model may invoke it by. Callers that police a tool by name (hook
-- matchers, for instance) must treat the whole set as one tool, or the model
-- picks a spelling and walks past them. An unregistered name is its own only
-- spelling.
toolNameSpellings :: Text -> [Text]
toolNameSpellings name = case findToolRegistration name of
  Just ToolRegistration{..} -> toolCanonicalName : toolAliases
  Nothing -> [name]

-- | Extract a registered tool's display target. A partial path is still useful
-- to the TUI when a malformed edit call is about to be rejected by execution.
toolTarget :: ToolCall -> Maybe Text
toolTarget call = case resolveTool call of
  Just (Right resolved) -> resolvedToolTarget resolved
  _ -> do
    registration <- findToolRegistration (functionName call)
    toolPartialTarget registration call

toolDefinitionForName :: Text -> Maybe ToolDef
toolDefinitionForName name = do
  ToolRegistration{..} <- findToolRegistration name
  find ((== name) . toolName) toolDefinitions <|> find ((== toolCanonicalName) . toolName) toolDefinitions

findToolRegistration :: Text -> Maybe ToolRegistration
findToolRegistration name = find (\registration -> name `elem` toolAliases registration) toolRegistry

executeResolvedTool :: Workspace -> ToolCall -> ResolvedTool -> IO ToolResult
executeResolvedTool ws call ResolvedTool{..} = resolvedToolExecute ws call

--------------------------------------------------------------------------------
-- Output Truncation
--------------------------------------------------------------------------------

maxToolOutputChars :: Int
maxToolOutputChars = 30000

-- | Truncate excessive tool output (capped at 30,000 characters and 1,000 lines).
truncateToolOutput :: Text -> Text
truncateToolOutput raw
  | T.length raw > maxToolOutputChars || length (T.lines raw) > maxLines =
      let lineSubset = take maxLines (T.lines raw)
          charSubset = T.take maxToolOutputChars (T.unlines lineSubset)
          truncatedNotice = "\n\n[Output truncated: showing "
            <> T.pack (show (length (T.lines charSubset)))
            <> " lines / "
            <> T.pack (show (T.length charSubset))
            <> " characters]"
      in charSubset <> truncatedNotice
  | otherwise = raw
  where
    maxLines = 1000

--------------------------------------------------------------------------------
-- Tool Execution against Workspace (IO)
--------------------------------------------------------------------------------

-- | Count non-empty target occurrences by starting offset, stopping after
-- two matches because the edit guard only needs to distinguish zero, one,
-- and multiple matches.
countOccurrencesUpToTwo :: Text -> Text -> Int
countOccurrencesUpToTwo needle haystack
  | T.null needle = 0
  | otherwise = go 0 haystack
  where
    go count _ | count >= 2 = 2
    go count remaining =
      let (_, suffix) = T.breakOn needle remaining
      in if T.null suffix
        then count
        else go (count + 1) (T.tail suffix)

-- | Check a canonical target for protected components below the workspace root.
-- The root is stripped first so a workspace whose own path contains a
-- protected directory name can still be modified normally.
isProtectedResolvedPath :: Workspace -> FilePath -> IO Bool
isProtectedResolvedPath ws fullPath =
  isProtectedPath <$> relativeToWorkspace ws fullPath

-- | Check the caller's spelling for protected components below the workspace
-- root. Absolute spellings must be made relative first so the root itself is
-- not treated as a protected target.
isProtectedRawPath :: Workspace -> FilePath -> IO Bool
isProtectedRawPath ws rawPath
  | isAbsolute rawPath = isProtectedPath <$> relativeToWorkspace ws rawPath
  | otherwise          = pure (isProtectedPath rawPath)

-- | Execute any supported tool within the given workspace directory.
executeCodingTool :: Workspace -> ToolCall -> IO ToolResult
executeCodingTool = executeProfileTool StandardTools

executeProfileTool :: ToolProfile -> Workspace -> ToolCall -> IO ToolResult
executeProfileTool profile ws call = fmap truncateResult $ case resolveTool call of
  _ | profile == Slimline -> case functionName call of
        "bash" -> case parseRunCommandArgs call of
          Left err -> pure (ToolError (T.pack err))
          Right args -> executeCommandWith (\cmd -> proc "/bin/bash" ["-c", cmd]) (wsRoot ws) args
        name -> pure (ToolError ("Unavailable tool: " <> name))
  Just (Left err) -> pure (ToolError err)
  Just (Right resolved) -> executeResolvedTool ws call resolved
  Nothing -> pure (ToolError ("Unknown tool function: " <> functionName call))
  where
    truncateResult = \case
      ToolSuccess out -> ToolSuccess (truncateToolOutput out)
      err             -> err

executeReadFile :: Workspace -> ReadFileArgs -> IO ToolResult
executeReadFile ws (ReadFileArgs path) = do
  pathRes <- resolveWorkspacePath ws path
  case pathRes of
    Left err -> pure $ ToolError (T.pack err)
    Right fullPath -> do
      exists <- doesFileExist fullPath
      if not exists
        then pure $ ToolError ("File not found: " <> T.pack path)
        else do
          res <- trySync (readContextBytes fullPath)
          case res of
            Left ex -> pure $ ToolError ("Read error: " <> T.pack (show ex))
            Right bytes ->
              let txt = TE.decodeUtf8With TE.lenientDecode bytes
              in pure $ ToolSuccess txt

executeReadWindow :: Workspace -> ReadWindowArgs -> IO ToolResult
executeReadWindow ws (ReadWindowArgs file window) =
  maybe id slice window <$> executeReadFile ws file
  where
    slice (start, end) = \case
      ToolSuccess txt ->
        ToolSuccess (T.concat (take (end - start + 1) (drop (start - 1) (linesKeepingEnds txt))))
      other -> other
    linesKeepingEnds txt
      | T.null txt = []
      | otherwise =
          let (line, rest) = T.break (== '\n') txt
              (newline, remaining) = T.splitAt 1 rest
          in (line <> newline) : linesKeepingEnds remaining

resolveWritablePath :: Workspace -> Text -> FilePath -> IO (Either Text FilePath)
resolveWritablePath ws action path = do
  rawProtected <- isProtectedRawPath ws path
  if rawProtected
    then pure (Left denied)
    else do
      pathRes <- resolveWorkspacePath ws path
      case pathRes of
        Left err -> pure (Left (T.pack err))
        Right fullPath -> do
          protected <- isProtectedResolvedPath ws fullPath
          pure $ if protected then Left denied else Right fullPath
  where
    denied = "Protected path: " <> action <> " denied to " <> T.pack path

executeWriteFile :: Workspace -> WriteFileArgs -> IO ToolResult
executeWriteFile ws (WriteFileArgs path content) = do
  pathRes <- resolveWritablePath ws "write" path
  either (pure . ToolError) writeResolved pathRes
  where
    writeResolved fullPath = do
      res <- trySync $ do
        createDirectoryIfMissing True (takeDirectory fullPath)
        BS.writeFile fullPath (TE.encodeUtf8 content)
      pure $ either
        (\ex -> ToolError ("Write error: " <> T.pack (show ex)))
        (\() -> ToolSuccess ("Successfully wrote " <> T.pack (show (T.length content)) <> " characters to " <> T.pack path))
        res

applyUniqueReplacement :: FilePath -> Text -> Text -> Text -> Either Text Text
applyUniqueReplacement path oldContent newContent txt =
  case countOccurrencesUpToTwo oldContent txt of
    0 -> Left ("Target content not found in '" <> T.pack path <> "'.")
    1 -> Right (T.replace oldContent newContent txt)
    matches -> Left ("Target content found multiple (" <> T.pack (show matches) <> ") times in '" <> T.pack path <> "'; replacement requires a unique match.")

replaceInResolvedFile :: FilePath -> FilePath -> Text -> Text -> IO ToolResult
replaceInResolvedFile path fullPath oldContent newContent = do
  exists <- doesFileExist fullPath
  if not exists
    then pure $ ToolError ("File not found: " <> T.pack path)
    else do
      readRes <- trySync (readContextBytes fullPath)
      case readRes of
        Left ex -> pure $ ToolError ("Read error: " <> T.pack (show ex))
        Right bytes ->
          let txt = TE.decodeUtf8With TE.lenientDecode bytes
          in case applyUniqueReplacement path oldContent newContent txt of
            Left err -> pure (ToolError err)
            Right updated -> do
              writeRes <- trySync (BS.writeFile fullPath (TE.encodeUtf8 updated))
              pure $ either
                (\ex -> ToolError ("Write error: " <> T.pack (show ex)))
                (\() -> ToolSuccess ("Successfully replaced content in " <> T.pack path <> "."))
                writeRes

executeReplaceFileContent :: Workspace -> ReplaceFileContentArgs -> IO ToolResult
executeReplaceFileContent ws (ReplaceFileContentArgs path oldContent newContent)
  | T.null oldContent = pure $ ToolError "The 'old_content' parameter cannot be empty."
  | otherwise = do
      pathRes <- resolveWritablePath ws "edit" path
      either (pure . ToolError) (\fullPath -> replaceInResolvedFile path fullPath oldContent newContent) pathRes

shellReadChunkBytes :: Int
shellReadChunkBytes = 8192

-- Each reader owns one buffer. The caller can still read it after timeout
-- cancels and joins both readers, even when a pipe never reached EOF.
readBoundedStream :: IORef BoundedCapture -> Handle -> IO ()
readBoundedStream buffer h = go
  where
    go = do
      chunk <- BS.hGetSome h shellReadChunkBytes
      unless (BS.null chunk) $ do
        modifyIORef' buffer (appendBoundedChunk chunk)
        go

writeExecOutput :: Handle -> Text -> IO Bool
writeExecOutput dst txt
  | T.null txt = pure True
  | otherwise =
      (BS.hPut dst (TE.encodeUtf8 txt) >> hFlush dst >> pure True) `catchIOError` \e ->
        if isResourceVanishedError e then pure False else ioError e

streamLenientToHandle :: Handle -> Handle -> IO ()
streamLenientToHandle src dst = go BS.empty (TE.streamDecodeUtf8With TE.lenientDecode)
  where
    go !pending decode = do
      chunk <- BS.hGetSome src shellReadChunkBytes
      if BS.null chunk
        then do
          _ <- writeExecOutput dst (TE.decodeUtf8With TE.lenientDecode pending)
          pure ()
        else case decode chunk of
          TE.Some txt rest next -> do
            keepGoing <- writeExecOutput dst txt
            if keepGoing then go rest next else hClose src

-- | Run a shell command in the workspace, killing its whole process group
-- (the shell plus anything it backgrounded) if it times out or is interrupted.
runForegroundShellWith
  :: (String -> CreateProcess)
  -> FilePath
  -> Text
  -> Maybe Int
  -> (Handle -> IO ())
  -> (Handle -> IO ())
  -> IO (Either Text ExitCode)
runForegroundShellWith launch root cmd mTimeout drainOut drainErr = do
  let secs = maybe 60 (max 1) mTimeout
      sh = (launch (T.unpack cmd))
        { cwd = Just root
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  res <- trySync (runGroupWithTimeout (secs * 1000000) sh drainOut drainErr)
  case res of
    Left ex -> pure $ Left ("Process execution failed: " <> T.pack (show ex))
    Right Nothing ->
      pure $ Left ("Command timed out after " <> T.pack (show secs) <> " seconds: " <> cmd)
    Right (Just code) -> pure $ Right code

runGroupWithTimeout
  :: Int
  -> CreateProcess
  -> (Handle -> IO ())
  -> (Handle -> IO ())
  -> IO (Maybe ExitCode)
runGroupWithTimeout micros cp drainOut drainErr =
  withForegroundProcess cp $ \killGroup (mIn, mOut, mErr, ph) -> do
    let collect = case (mIn, mOut, mErr) of
          (Just hIn, Just hOut, Just hErr) -> do
            hClose hIn
            withAsync (drainOut hOut) $ \outA ->
              withAsync (drainErr hErr) $ \errA -> do
                -- Drain the pipes before waiting: 'waitForProcess' is a blocking
                -- foreign call the timeout cannot always interrupt.
                wait outA
                wait errA
                waitForProcess ph
          _ -> ioError (userError "runForegroundShellWith: process pipes were not created")
    result <- timeout micros collect
    when (isNothing result) killGroup
    pure result

executeRunCommand :: FilePath -> RunCommandArgs -> IO ToolResult
executeRunCommand = executeCommandWith shell

executeCommandWith :: (String -> CreateProcess) -> FilePath -> RunCommandArgs -> IO ToolResult
executeCommandWith launch root (RunCommandArgs cmd mTimeout) = do
  let newBuffer = newIORef (emptyBoundedCapture shellCaptureHeadBytes shellCaptureTailBytes)
  out <- newBuffer
  err <- newBuffer
  outcome <- runForegroundShellWith launch root cmd mTimeout
    (readBoundedStream out) (readBoundedStream err)
  outStream <- finalizeBoundedCapture <$> readIORef out
  errStream <- finalizeBoundedCapture <$> readIORef err
  case outcome of
    Left failure -> pure $ ToolError (failure <> formatPartialOutput outStream errStream)
    Right exitCode -> do
      let codeInt = case exitCode of
            ExitSuccess   -> 0
            ExitFailure c -> c
      mLogPath <-
        if needsCapturedShellSpill outStream errStream
          then spillCapturedShellOutput codeInt outStream errStream
          else pure Nothing
      pure $ ToolSuccess (formatCapturedShellResult codeInt outStream errStream mLogPath)

-- | Run a '--exec' command in the workspace, streaming leniently decoded UTF-8
-- stdout and stderr directly to the provided handles so output is neither
-- buffered unboundedly in memory nor silently truncated. 'Nothing' keeps the
-- shell runner's 60-second default timeout. A timeout or launch failure writes
-- a newline-terminated message to @errHandle@ and returns exit status 1.
runExecCommand :: FilePath -> Maybe Int -> Text -> Handle -> Handle -> IO ExitCode
runExecCommand root mTimeout cmd outHandle errHandle = do
  outcome <- runForegroundShellWith shell root cmd mTimeout
    (`streamLenientToHandle` outHandle)
    (`streamLenientToHandle` errHandle)
  case outcome of
    Left err -> do
      _ <- writeExecOutput errHandle (err <> "\n")
      pure (ExitFailure 1)
    Right code -> pure code

executeListDir :: Workspace -> ListDirArgs -> IO ToolResult
executeListDir ws (ListDirArgs path) = do
  pathRes <- resolveWorkspacePath ws path
  case pathRes of
    Left err -> pure $ ToolError (T.pack err)
    Right fullPath -> do
      dirExists <- doesDirectoryExist fullPath
      if not dirExists
        then pure $ ToolError ("Directory does not exist: " <> T.pack path)
        else do
          res <- trySync (listDirectory fullPath)
          case res of
            Left ex -> pure $ ToolError ("List directory error: " <> T.pack (show ex))
            Right entries ->
              pure $ ToolSuccess (T.unlines (map T.pack entries))

executeFindFiles :: Workspace -> FindFilesArgs -> IO ToolResult
executeFindFiles ws (FindFilesArgs pat searchPath) = do
  pathRes <- resolveWorkspacePath ws searchPath
  case pathRes of
    Left err -> pure $ ToolError (T.pack err)
    Right startDir -> do
      dirExists <- doesDirectoryExist startDir
      if not dirExists
        then pure $ ToolError ("Directory not found: " <> T.pack searchPath)
        else do
          matches <- workspaceFiles ws startDir collect (lengthAtLeast 100) []
          let limited = reverse matches
              resText = if null limited
                then "No matching files found."
                else T.unlines (map T.pack limited)
          pure $ ToolSuccess resText
  where
    collect matches (rel, _)
      | matchPattern pat rel = pure (rel : matches)
      | otherwise = pure matches

-- Walk in filesystem order, stopping as soon as the consumer has enough.
-- Ignored names, symlinks and unreadable directories retain their old behavior.
workspaceFiles :: Workspace -> FilePath -> (a -> (FilePath, FilePath) -> IO a) -> (a -> Bool) -> a -> IO a
workspaceFiles ws start consume done initial = do
  inSessionStore <- sessionStoreExclusion
  walk inSessionStore start initial
  where
    ignoredDirs = [".git", "dist-newstyle", ".env", ".cabal-sandbox", "node_modules"]

    walk inSessionStore current acc = do
      entriesRes <- trySync (listDirectory current)
      case entriesRes of
        Left _ -> pure acc
        Right entries -> visit inSessionStore current entries acc

    visit _ _ [] acc = pure acc
    visit _ _ _ acc | done acc = pure acc
    visit inSessionStore current (entry : entries) acc
      | reservedCredentialName entry || entry `elem` ignoredDirs || inSessionStore full =
          visit inSessionStore current entries acc
      | otherwise = do
          isSymlink <- pathIsSymbolicLink full
          next <- if isSymlink
            then pure acc
            else do
              isDir <- doesDirectoryExist full
              if isDir
                then walk inSessionStore full acc
                else do
                  rel <- relativeToWorkspace ws full
                  consume acc (rel, full)
          visit inSessionStore current entries next
      where full = current </> entry

lengthAtLeast :: Int -> [a] -> Bool
lengthAtLeast n = (>= n) . length

-- | Pattern matcher for find_files: '*' wildcards match across path separators
-- in linear time via 'matchStarGlob', while non-wildcard patterns match as
-- substrings of either the filename or the full relative path.
matchPattern :: Text -> FilePath -> Bool
matchPattern p fp =
  let name = T.pack (takeFileName fp)
      full = T.pack fp
  in if "*" `T.isInfixOf` p
       then matchStarGlob p name || matchStarGlob p full
       else p `T.isInfixOf` name || p `T.isInfixOf` full

grepMatchLimit :: Int
grepMatchLimit = 100

mkGrepLineMatcher :: Bool -> Text -> Text -> Bool
mkGrepLineMatcher True query = (query `T.isInfixOf`)
mkGrepLineMatcher False query =
  let needle = T.toLower query
  in (needle `T.isInfixOf`) . T.toLower

formatGrepMatch :: FilePath -> Int -> Text -> Text
formatGrepMatch rel lineNum line =
  T.pack rel <> ":" <> T.pack (show lineNum) <> ": " <> line

formatGrepResults :: [Text] -> Text
formatGrepResults [] = "No matches found."
formatGrepResults matches = T.unlines matches

hasBinaryPrefix :: BS.ByteString -> Bool
hasBinaryPrefix = BS.any (== 0) . BS.take 1024

grepFileBytes :: (Text -> Bool) -> FilePath -> BS.ByteString -> [Text]
grepFileBytes matchesLine rel bytes
  | hasBinaryPrefix bytes = []
  | otherwise =
      [ formatGrepMatch rel lineNum line
      | (lineNum, line) <- zip [1 :: Int ..] (T.lines txt)
      , matchesLine line
      ]
  where
    txt = TE.decodeUtf8With (\_ _ -> Just ' ') bytes

grepSingleFile :: (Text -> Bool) -> FilePath -> FilePath -> IO [Text]
grepSingleFile matchesLine rel full = do
  res <- trySync (readContextBytes full)
  pure $ case res of
    Left _ -> []
    Right bytes -> grepFileBytes matchesLine rel bytes

grepHandleLimited :: (Text -> Bool) -> FilePath -> Int -> Handle -> IO [Text]
grepHandleLimited matchesLine rel limit handle = go 1 limit []
  where
    go _ remaining acc | remaining <= 0 = pure (reverse acc)
    go lineNum remaining acc = do
      eof <- hIsEOF handle
      if eof
        then pure (reverse acc)
        else do
          bytes <- BSC.hGetLine handle
          let line = TE.decodeUtf8With (\_ _ -> Just ' ') bytes
          if matchesLine line
            then go (lineNum + 1) (remaining - 1) (formatGrepMatch rel lineNum line : acc)
            else go (lineNum + 1) remaining acc

-- Check the same binary prefix as the direct-file path before reading
-- lines. The handle is bracketed even when the limit ends a search early.
grepFileLimited :: (Text -> Bool) -> Int -> FilePath -> FilePath -> IO [Text]
grepFileLimited matchesLine limit rel full = do
  result <- trySync $ withBinaryFile full ReadMode $ \handle -> do
    prefix <- BS.hGet handle 1024
    if BS.any (== 0) prefix
      then pure []
      else do
        hSeek handle AbsoluteSeek 0
        grepHandleLimited matchesLine rel limit handle
  pure (fromRight [] result)

grepDirectory :: Workspace -> (Text -> Bool) -> FilePath -> IO [Text]
grepDirectory ws matchesLine startPath =
  reverse <$> workspaceFiles ws startPath collect (lengthAtLeast grepMatchLimit) []
  where
    collect matches (rel, full) = do
      found <- grepFileLimited matchesLine (grepMatchLimit - length matches) rel full
      pure (reverse found ++ matches)

data GrepTarget = GrepDirectory | GrepFile | GrepMissing

classifyGrepTarget :: FilePath -> IO GrepTarget
classifyGrepTarget path =
  (classify <$> Posix.getFileStatus path) `catchIOError` const (pure GrepMissing)
  where
    classify st = if Posix.isDirectory st then GrepDirectory else GrepFile

grepResolvedPath :: Workspace -> (Text -> Bool) -> FilePath -> FilePath -> IO ToolResult
grepResolvedPath ws matchesLine searchPath startPath =
  classifyGrepTarget startPath >>= \case
    GrepFile -> do
      rel <- relativeToWorkspace ws startPath
      ToolSuccess . formatGrepResults <$> grepSingleFile matchesLine rel startPath
    GrepDirectory ->
      ToolSuccess . formatGrepResults <$> grepDirectory ws matchesLine startPath
    GrepMissing ->
      pure $ ToolError ("Path does not exist: " <> T.pack searchPath)

executeGrepSearch :: Workspace -> GrepSearchArgs -> IO ToolResult
executeGrepSearch ws (GrepSearchArgs query searchPath caseSensitive) = do
  pathRes <- resolveWorkspacePath ws searchPath
  case pathRes of
    Left err -> pure $ ToolError (T.pack err)
    Right startPath ->
      grepResolvedPath ws (mkGrepLineMatcher caseSensitive query) searchPath startPath

executeWebFetch :: WebFetchArgs -> IO ToolResult
executeWebFetch (WebFetchArgs url) = do
  mgrRes <- trySync (newManager tlsManagerSettings)
  case mgrRes of
    Left ex -> pure $ ToolError ("Failed to create HTTP manager: " <> T.pack (show ex))
    Right mgr -> do
      reqRes <- trySync (parseRequest (T.unpack url))
      case reqRes of
        Left ex -> pure $ ToolError ("Invalid URL '" <> url <> "': " <> T.pack (show ex))
        Right req -> do
          let req' = req { requestHeaders = [("User-Agent", userAgent)] }
          respRes <- trySync $ withResponse req' mgr $ \resp -> do
            let status = responseStatus resp
            if not (statusIsSuccessful status)
              then pure $ ToolError ("HTTP " <> T.pack (show (statusCode status)) <> " fetching " <> url)
              else do
                -- Allow one extra code point, at up to four UTF-8 bytes each,
                -- so the existing character cap still detects truncation.
                bytes <- brReadSome (responseBody resp) (4 * (maxToolOutputChars + 1))
                let txt = TE.decodeUtf8With TE.lenientDecode (BSL.toStrict bytes)
                pure $ ToolSuccess (truncateToolOutput txt)
          case respRes of
            Left ex -> pure $ ToolError ("HTTP fetch error: " <> T.pack (show ex))
            Right result -> pure result

executeWebSearch :: WebSearchArgs -> IO ToolResult
executeWebSearch (WebSearchArgs query) =
  pure $ ToolSuccess ("Search query recorded: '" <> query <> "'. No external search provider configured; use WebFetch to retrieve URLs.")

executeTodoWrite :: FilePath -> TodoWriteArgs -> IO ToolResult
executeTodoWrite root (TodoWriteArgs tasks) = do
  result <- trySync (writeChecklist root tasks)
  case result of
    Left ex ->
      pure $ ToolError ("TodoWrite error: " <> T.pack (show ex))
    Right () ->
      pure $ ToolSuccess ("Saved " <> T.pack (show (length tasks)) <> " todo items to .claude/todos.json.")

executePushNotification :: PushNotificationArgs -> IO ToolResult
executePushNotification (PushNotificationArgs title msg) = do
  res <- sendDesktopNotification title msg
  case res of
    Just err -> pure $ ToolError ("Notification failed: " <> err)
    Nothing -> do
      let (sentTitle, sentMsg) = limitNotificationText title msg
          prefix = if sentTitle /= title || sentMsg /= msg
                   then "Dispatched notification (truncated): "
                   else "Dispatched notification: "
      pure $ ToolSuccess (prefix <> sentTitle <> " - " <> sentMsg)

executeEnterWorktree :: FilePath -> EnterWorktreeArgs -> IO ToolResult
executeEnterWorktree root (EnterWorktreeArgs name) = do
  res <- createWorktree root name
  case res of
    Left err -> pure $ ToolError err
    Right wtPath -> pure $ ToolSuccess ("Created and entered worktree: " <> T.pack wtPath)

executeExitWorktree :: FilePath -> IO ToolResult
executeExitWorktree root = do
  isWt <- isWorktreeDirectory root
  if isWt
    then pure $ ToolSuccess "Exited worktree and restored workspace root."
    else pure $ ToolError "Not currently inside a worktree."

executeSkill :: FilePath -> SkillToolArgs -> IO ToolResult
executeSkill root (SkillToolArgs name mArgs) = do
  catalog <- discoverSkills root
  case Map.lookup name catalog of
    Nothing -> pure $ ToolError ("Skill not found: " <> name)
    Just sk
      | skillDisableModelInvocation sk ->
          pure $ ToolError ("Model invocation is disabled for skill '" <> name <> "'.")
      | otherwise -> do
          expanded <- expandSkillContent root mArgs (skillContent sk)
          pure $ case expanded of
            Left err -> ToolError ("Skill '" <> name <> "': " <> err)
            Right content -> ToolSuccess ("Skill '" <> name <> "' content:\n" <> content)

globalBgRegistry :: BackgroundRegistry
globalBgRegistry = unsafePerformIO newBackgroundRegistry
{-# NOINLINE globalBgRegistry #-}

-- | Stop every background task this process started, so none outlive Hach.
stopBackgroundTasks :: IO ()
stopBackgroundTasks = stopAllBackgroundProcesses globalBgRegistry

globalTaskStore :: TVar TaskStore
globalTaskStore = unsafePerformIO (newTVarIO emptyTaskStore)
{-# NOINLINE globalTaskStore #-}

executeTaskCreate :: FilePath -> TaskCreateArgs -> IO ToolResult
executeTaskCreate root (TaskCreateArgs name mCmd) = do
  case mCmd of
    Just cmd | not (T.null (T.strip cmd)) -> do
      tid <- spawnBackgroundProcess globalBgRegistry root cmd
      atomically $ modifyTVar' globalTaskStore (\s -> snd (createTaskWithId s (unTaskId tid) name))
      pure $ ToolSuccess ("Created background task " <> unTaskId tid <> " running: " <> cmd)
    _ -> do
      t <- atomically $ do
        s <- readTVar globalTaskStore
        let (newTask, s') = createTask s name
        writeTVar globalTaskStore s'
        pure newTask
      pure $ ToolSuccess ("Created task " <> taskId t <> ": " <> taskTitle t)

executeTaskGet :: TaskGetArgs -> IO ToolResult
executeTaskGet (TaskGetArgs (TaskId tid)) = do
  store <- readTVarIO globalTaskStore
  case getTask store tid of
    Nothing -> pure $ ToolError ("Task not found: " <> tid)
    Just t  -> pure $ ToolSuccess (formatTaskList [t])

-- | A shared view for TaskList and /tasks. Checklists survive a restart;
-- tracked tasks retain their independent in-memory lifecycle and controls.
executeTaskList :: FilePath -> IO ToolResult
executeTaskList root = do
  checklist <- readChecklist root
  store <- readTVarIO globalTaskStore
  let ts = listTasks store
      checklistSections = case checklist of
        Left err -> ["Checklist error (.claude/todos.json): " <> err]
        Right [] -> []
        Right items -> ["Checklist:\n" <> T.unlines (map ("- [ ] " <>) items)]
      taskSections = ["Background tasks:\n" <> formatTaskList ts | not (null ts)]
      sections = checklistSections <> taskSections
  pure $ ToolSuccess $ if null sections then "No active tasks." else T.intercalate "\n" sections

executeTaskUpdate :: TaskUpdateArgs -> IO ToolResult
executeTaskUpdate (TaskUpdateArgs (TaskId tid) st) = do
  res <- atomically $ do
    s <- readTVar globalTaskStore
    case getTask s tid of
      Nothing -> pure (Left ("Task not found: " <> tid))
      Just _  -> do
        writeTVar globalTaskStore (updateTask s tid st)
        pure (Right ())
  case res of
    Left err -> pure $ ToolError err
    Right () -> pure $ ToolSuccess ("Updated task " <> tid <> " status to " <> st)

executeTaskStop :: TaskStopArgs -> IO ToolResult
executeTaskStop (TaskStopArgs tid) = do
  res <- stopBackgroundProcess globalBgRegistry tid
  case res of
    Right () -> do
      atomically $ modifyTVar' globalTaskStore (\s -> updateTask s (unTaskId tid) "stopped")
      pure $ ToolSuccess ("Stopped task " <> unTaskId tid)
    Left err -> pure $ ToolError ("Failed to stop task " <> unTaskId tid <> ": " <> err)

executeMonitor :: MonitorArgs -> IO ToolResult
executeMonitor (MonitorArgs tid) = do
  mRes <- getBackgroundOutput globalBgRegistry tid
  case mRes of
    ToolSuccess out ->
      pure $ ToolSuccess ("Task " <> unTaskId tid <> " output:\n" <> if T.null out then "(no output recorded yet)" else out)
    err -> pure err

executeAskUserQuestion :: AskUserQuestionArgs -> IO ToolResult
executeAskUserQuestion (AskUserQuestionArgs q opts) = do
  let optsTxt = if null opts then "" else "\nOptions:\n" <> T.unlines (map (\o -> "- " <> o) opts)
  pure $ ToolSuccess ("Prompted user: " <> q <> optsTxt)
