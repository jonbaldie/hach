# Hach

A minimalist, principled agentic coding harness in Haskell.

## Language

**Checklist**:
The workspace's replaceable list of work reminders, retained across runs. Checklist items have no task identifier, process, or execution status.
_Avoid_: Background task list

**Tracked Task**:
An individually identified work item with a mutable status for the current run. A background task is a tracked task associated with a command.
_Avoid_: Checklist item

**Hach**:
The canonical name for the project, CLI binary, Cabal package, and repository.
_Avoid_: Agent, Hatch, agent-harness

**Harness**:
The autonomous interaction runtime coordinating the policy loop between an LLM and local workspace tools.
_Avoid_: Framework, wrapper

**Free Monad Core**:
The core design pattern structuring agent interactions as a free monad over an interaction signature functor.
_Avoid_: Callback framework, reactive engine

**Tap**:
The dedicated Homebrew tap repository (`jonbaldie/homebrew-tap`) serving distribution formulae for macOS.
_Avoid_: Core formula, brew package

**Transcript**:
The unified, chronological stream of interaction events displayed in the TUI, interleaving user input, assistant prose, tool calls, and system notices.
_Avoid_: Dialogue history, conversation log

**Transcript Item**:
An individual chronological entry within the transcript (user prompt, assistant message, system message, notice, or tool card).
_Avoid_: History item, chat message

**Tool Card**:
A transcript item representing an invoked tool call, tracking its identifier, parameters, execution lifecycle, and output.
_Avoid_: Tool item, activity card

**Provider**:
The inference service or agent runtime a run talks to: `openrouter` (the default), `openai-compatible`, `opencode-go`, `chatgpt`, `antigravity`, or `xai`. Each provider has its own authentication, endpoint, and capability contract.
_Avoid_: Backend, vendor

**Inference Connection**:
The resolved **Provider**, API root, and optional API key or transport target for a session role (the primary run or a **Critic**). Each role's connection is resolved independently and does not share credentials across **Providers**.
_Avoid_: Client, endpoint config

**Critic**:
An independent reviewer that the main model can consult through the `critic` tool. Each call sends a bounded transcript to a fresh context and returns one text reply. The main model treats the reply as advice.
_Avoid_: Reviewer, Judge, Verifier

**Tool Execution Owner**:
Whether tool calls in a run are executed by Hach's own `Free Monad Core` interpreter (`HachOwnedTools`) or delegated to an external agent (`ExternalAgentTools`). The owner determines which Hach-owned features (such as `/goal`, compaction, tool profiles, and local permission rules) apply.
_Avoid_: Tool backend, execution mode

**External Agent**:
A standalone coding runtime (such as Antigravity via `agy acp --stdio`) that Hach drives over ACP. The external agent owns its prompt loop, conversation context, and tool execution while Hach streams replies, renders tool activity, and mediates approval requests.
_Avoid_: Subagent, plugin runner
