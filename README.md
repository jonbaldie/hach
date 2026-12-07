# Hach: Haskell Agentic Coding Harness

[![CI](https://github.com/jonbaldie/hach/actions/workflows/ci.yml/badge.svg)](https://github.com/jonbaldie/hach/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

Hach is a coding harness written in Haskell. It runs an autonomous loop between an LLM and your local workspace to read files, edit code, and run terminal commands.

## Installation

**Upgrading?** [Move your Hach settings and permission rules before installing](#configuration).

### Homebrew (macOS)

```bash
brew install jonbaldie/tap/hach
```

### Update Hach

Run `hach update` to install the latest stable release. For a Homebrew install,
Hach uses the Homebrew installation that owns the executable. For a standalone
install, Hach verifies the release checksum and replaces the executable you
launched. Your user needs to own that file and have write access to its directory.

### Build from source

The checked-in release freeze file requires GHC 9.12.1. Install GHC 9.12.1 and Cabal 3.10 or later, then clone and build:

```bash
git clone https://github.com/jonbaldie/hach.git
cd hach
cabal update
cabal build exe:hach
```

To try another GHC version, copy the project file and build with the copy. Cabal resolves dependencies without the release freeze file but retains the project constraints. Other compiler versions are not supported. GHC 9.8.4 builds successfully with this method. GHC 9.12.4 built successfully on Linux with this method. The resulting dependency plan is not reproducible unless you freeze the separate plan.

```bash
cp cabal.project cabal.source.project
cabal update
cabal build exe:hach --project-file=cabal.source.project
```

### Docker

Build the production Docker image:

```bash
docker build -t hach .
```

Run interactively in your current directory:

```bash
docker run --cpus=2 --memory=2g -it --rm \
  -e OPENROUTER_API_KEY="$OPENROUTER_API_KEY" \
  -v "$(pwd)":/workspace \
  hach
```

Or run headless:

```bash
docker run --cpus=2 --memory=2g --rm \
  -e OPENROUTER_API_KEY="$OPENROUTER_API_KEY" \
  -v "$(pwd)":/workspace \
  hach --no-tui "Run the test suite and fix any errors"
```

To use an OpenAI-compatible API instead, pass its settings as environment variables. From inside the container, `localhost` refers to the container itself. To reach a server on the host, use `host.docker.internal` on Docker Desktop, or add `--add-host=host.docker.internal:host-gateway` on Linux:

```bash
docker run --cpus=2 --memory=2g -it --rm \
  --add-host=host.docker.internal:host-gateway \
  -e HACH_PROVIDER=openai-compatible \
  -e OPENAI_BASE_URL=http://host.docker.internal:8080/v1 \
  -e OPENAI_MODEL=local-model \
  -v "$(pwd)":/workspace \
  hach
```

Hach saves conversations under the container user's home, `/home/hach`, not in `/workspace`. With `--rm` and no volume, they are lost when the container exits. To keep them for `--continue`, mount a volume at that home in any command above. Hach uses the home only if it is a real directory (not a symlink) owned by the container user (uid 1000), no other user can write to it, it is not inside a Git checkout, and any existing `.hach` directory is private (mode 700). A new named volume meets these conditions. A bind-mounted host directory often does not. Do not run the container with a different `--user`. The volume also holds Hach's other home data, including saved sign-in credentials, so protect it as you would `~/.hach`:

```bash
docker run --cpus=2 --memory=2g -it --rm \
  -e OPENROUTER_API_KEY="$OPENROUTER_API_KEY" \
  -v hach-home:/home/hach \
  -v "$(pwd)":/workspace \
  hach
```

### Development container

Build the development Docker image:

```bash
docker build -f dev.Dockerfile -t hach:dev .
```

Start an interactive shell or run tests inside the container:

```bash
docker run --cpus=2 --memory=2g -it --rm -v "$(pwd)":/workspace hach:dev
```

## Quickstart

Start the interactive terminal interface:

```bash
hach
```

You can pass a prompt directly:

```bash
hach "Inspect the src directory and list all modules"
```

`hach --slimline` advertises and accepts just one model tool, `bash`, which runs `/bin/bash -c` in the workspace under the usual command permissions and hooks. This is a smaller tool menu, not a shell sandbox. Instead of embedding project instructions in the first request, Hach asks the model to read and follow the first existing `AGENTS.md`, `AGENT.md`, or `CLAUDE.md` using Bash. It needs command permission to do so. `--append-system-prompt` still adds your text verbatim. The small prefix excludes that text, the task, conversation history, and tool output. Omit `--slimline` for the standard toolset and inline guidelines.

Submitting a prompt keeps keyboard focus in the prompt box, so you can draft your next message while Hach works. Wait for the reply before pressing Enter, unless you want to interrupt the current run and start a new one.

The transcript follows new output. Use Page Up or Page Down to browse earlier messages. With Transcript focused, press End to follow new output again. By default, drag to select text and copy it with your terminal's copy shortcut. Start `hach --mouse` to use the wheel, trackpad, or clickable **↓ Latest** button in Hach instead of plain drag-to-select. `--no-mouse` explicitly restores native selection.

Use `/new` or `/clear` to start a fresh conversation in the same window. Both
commands cancel a running turn and clear the current transcript.

To run without the terminal user interface, add the --no-tui flag:

```bash
hach --no-tui "Run the test suite and fix any errors"
```

To run one shell command in the workspace and exit with its status, without
starting the agent, use `--exec`:

```bash
hach --exec "cabal build"
```

Hach stops an `--exec` command after 60 seconds by default. When that happens
it kills the command's process group, writes `Command timed out after 60
seconds: CMD` to standard error and exits with status 1. To give a longer command
more time, pass `--exec-timeout SECONDS`, a whole number of seconds from 1 to
604800 (one week):

```bash
hach --exec-timeout 1800 --exec "cabal build"
```

`--exec-timeout` only applies to `--exec`. It does not change the timeouts of
commands the agent runs.

To list every command-line option, run `hach --help`.

## Saved conversations

Hach writes transcripts to `~/.hach/sessions/<workspace-key>/<session-id>.jsonl`. The key is a SHA-256 digest of the canonical workspace path and its filesystem device and inode numbers. Symlink aliases share history; a different path or a replacement directory with a different inode gets a separate history. A running session keeps saving under the workspace key it selected at startup. The adjacent `.meta.json` file records the model, provider and usage; `.goal.json` exists while a goal is active. These are private, **unencrypted** files and can contain prompts, replies and tool output. Delete the workspace-key directory with Hach closed to remove that workspace’s saved history.

Run `hach --continue` from the original workspace to resume. If no matching home session exists, Hach still reads older transcripts from `.agents/sessions/` or `.agent/sessions/` in that workspace. New checkpoints go only to the home store. If the home store cannot be used, for example because HOME is inside a Git checkout, `--continue` and `--session-id` also fall back to those workspace copies and print a warning, because a copy may be older than your latest session. Hach neither deletes the old files nor imports old workspace goal sidecars as active instructions. Review and remove old copies yourself if they should no longer be resumable.

## Configuration

**Before upgrading from 0.1.26 or earlier:** move your Hach settings and policy first. The new binary does not import, edit, or warn about settings in `.claude` or `.agents`. Rules left only there will no longer protect Hach.

| Copy Hach settings from the previously active file | To |
| --- | --- |
| `~/.claude/settings.json` or `~/.agents/settings.json` | `~/.config/hach/settings.json` |
| `.claude/settings.json` or `.agents/settings.json` in the project | `.hach/settings.json` |
| `.claude/settings.local.json` or `.agents/settings.local.json` in the project | `.hach/settings.local.json` (keep personal overrides out of Git) |

If you used `CLAUDE_CONFIG_DIR`, check that location for your old user settings too. Copy `permission_rules` and native Hach hooks (such as `pre_tool_use`); leave Claude’s `PreToolUse` and `permissions.deny` in Claude’s file. Review model and provider choices rather than copying Claude’s model. Test a known denied action before resuming work. Administrators must also [move managed `/goal` restrictions](docs/goal-trust.md#hook-restrictions) before rollout.

For example, after `hach auth login chatgpt`, set `{"llm_provider":"chatgpt","model":"gpt-6.2-astra"}` in `~/.config/hach/settings.json` if `hach auth models chatgpt` lists that model. Then run `hach` without flags. Project settings override user settings, local settings override project settings, and `--model` overrides all three. Missing settings are optional; invalid Hach settings stop startup and name the file.

Hach uses one inference provider per run:

- `chatgpt` uses your eligible ChatGPT subscription through OpenAI's Responses API. Hach runs the tools.
- `xai` uses Grok Build through the official `grok` CLI. Grok runs the tools.
- `openrouter` is the default. It uses the OpenRouter API at `https://openrouter.ai/api/v1` and needs an OpenRouter API key.
- `openai-compatible` sends requests to any API that implements the OpenAI Chat Completions interface. Examples include a hosted gateway, a self-hosted server with a bearer token, or an unauthenticated local server.

Choose the provider with `--provider`, the `HACH_PROVIDER` environment variable, or `llm_provider` in `settings.json`. Each setting is resolved in this order: command-line flag, process environment, `.env` file, then `settings.json`. OpenRouter can also use a key saved by `hach auth login openrouter`. Hach never stores keys in settings or sessions.

The API-key providers use separate variables. Hach does not fall back from one provider's key or model to the other's.

| Setting | `openrouter` | `openai-compatible` |
| --- | --- | --- |
| API key | `OPENROUTER_API_KEY` or a saved OpenRouter login | `OPENAI_API_KEY` (optional; sent as a bearer token when set) |
| Model | `--model`, `OPENROUTER_MODEL`, line 2 of `.env`, `model` in settings | `--model`, `OPENAI_MODEL`, `model` in settings |
| API root | `--base-url`, else `https://openrouter.ai/api/v1` | `--base-url`, `OPENAI_BASE_URL`, `llm_base_url` in settings, else `https://api.openai.com/v1` |

In the TUI, if the connection to ChatGPT, OpenRouter, or an OpenAI-compatible endpoint drops or times out, Hach retries the pending request up to three times, waiting 1, 2, and 4 seconds. Hach shows each retry in the transcript, and you can cancel while waiting. Completed tools do not run again. Any attempt the provider receives may count toward billing or plan limits. HTTP errors, goal evaluations, and headless requests are not retried this way.

Hach passes the model identifier to the API exactly as you give it. OpenRouter mode ignores `OPENAI_BASE_URL` and `llm_base_url`, so only an explicit `--base-url` changes where an OpenRouter key is sent.

### ChatGPT subscription

On your local machine, authorize **Hach** in the browser, then choose a model returned for your account:

```bash
hach auth login chatgpt
hach auth models chatgpt
hach --provider chatgpt --model MODEL_FROM_LIST
```

The same options work with `--print` and `--no-tui`. In the TUI, the `/model` picker includes models available on your plan. `/model NAME` selects a model on the current provider. A resumed ChatGPT session stays on the plan, including its `/goal` checks. Tool approval and hooks remain Hach's responsibility.

In the TUI, open `/model` and type to search configured providers. Press Enter to select a model or Tab to toggle its favorite. Press `Ctrl+P` to cycle your favorites. If a provider accepts manual IDs, enter `/model PROVIDER MODEL_ID`. Configure alternate providers in your environment or user settings. The next turn uses the selected provider and includes earlier conversation context. Switching to a different model resets reasoning effort to that model’s provider default. Use `/effort` to choose a level when the model advertises options.

Sign-in requires a local browser. Hach refreshes the saved OAuth session without opening an OS keychain. If you signed in with the old keychain-backed version, run `hach auth login chatgpt` once more. Hach does not read or delete the old entry. Hach does not import Codex credentials or read an API key for this provider. It uses a fixed OpenAI endpoint and does not fall back to billed inference. If access expires, sign in again. If quota runs out, [manage ChatGPT usage](https://chatgpt.com/settings/usage).

This integration is for local use. See OpenAI's [ChatGPT plan usage guide](https://developers.openai.com/cookbook/articles/sign-in-with-chatgpt) for eligibility and restrictions.

### Grok Build (xAI OAuth)

Install the official [Grok Build CLI](https://docs.grok.com/build/overview#install)
and put `grok` on your `PATH`. Then sign in through Hach:

```bash
hach auth login xai
hach auth models xai
hach --provider xai
```

Use `--model ID` to choose a model listed for your account. Use `--print` or
`--no-tui` to run without the TUI.

Grok opens the browser, stores the login, and refreshes it. Hach uses Grok's
[public ACP interface](https://docs.grok.com/build/cli/headless-scripting#acp)
and requires Grok to offer cached sign-in. Hach does not read OAuth credentials
or pass `XAI_API_KEY` to Grok. It uses a separate Grok home at `~/.hach/xai`,
so signing in to Grok outside Hach does not sign you in to Hach. If the login
expires, run `hach auth login xai` again. Usage follows your Grok Build plan
and [xAI’s terms](https://x.ai/legal/terms-of-service).

Grok runs tools under its own policies. Hach responds to approval requests Grok
sends, but cannot enforce Hach hooks, permission rules, plan mode, `/goal`,
context compaction, or Hach turn and budget limits on Grok. Saved-session resume
is not supported for this provider. Hach also refuses Grok configuration that
could change authentication or tool permissions, including a project `.grok`
or `.mcp.json`.

### OpenRouter

Run `hach auth login openrouter` in a terminal and enter your key at the hidden prompt. Then run `hach --model MODEL` from any project. The saved key is used only for the default OpenRouter endpoint. An explicit process key takes precedence, followed by the project's `.env` key, then the saved key.

Hach saves your OpenRouter key in `~/.hach/auth/.hach-openrouter-key` and your ChatGPT session in `~/.hach/auth/.hach-chatgpt-session`. These owner-only files contain **unencrypted credentials**. Other processes running as you can read them, as can anyone with access to a backup of the files. When the file for a provider is absent, Hach can still read a private credential file of the same name directly under `~`. New logins and token refreshes write to `~/.hach/auth/` and leave the old file intact. When `HOME` points away from your OS account home, Hach skips saved credentials and refuses to save new ones.

Alternatively, set the key and model as environment variables:

```bash
export OPENROUTER_API_KEY="your-api-key"
export OPENROUTER_MODEL="~openai/gpt-luna-latest"
```

You can also put them in a `.env` file:

```text
OPENROUTER_API_KEY=your-api-key
OPENROUTER_MODEL=~openai/gpt-luna-latest
```

You can pass `--model` on the command line instead:

```bash
hach --model "~openai/gpt-luna-latest" "Your prompt"
```

### Sign out of a provider

Run `hach auth logout PROVIDER` with `openrouter`, `chatgpt`, `xai`, or
`antigravity`. In a session, enter `/logout`, use the arrow keys to choose a
provider, then press Enter. Press Esc to cancel. Signing out of the active or
startup provider saves the conversation and closes the session.

Signing out of OpenRouter or ChatGPT removes Hach's saved credentials,
including legacy files. An OpenRouter key supplied through the environment or
`.env` still works. Grok Build signs out through its CLI using Hach's private
Grok home. For Antigravity, Hach opens `agy` in your terminal. Enter `/logout`
there to sign out of the shared Antigravity account, then exit `agy`.

### OpenAI-compatible APIs

The base URL is the API root, including any version or gateway prefix. Leave off `/chat/completions`, because Hach appends it. For example, `https://api.example.com/v1` sends requests to `https://api.example.com/v1/chat/completions`. Hach refuses a URL that already ends in `/chat/completions`, or that contains credentials, a query string or a fragment.

This example uses a hosted or self-hosted API that expects a bearer token:

```bash
export HACH_PROVIDER=openai-compatible
export OPENAI_BASE_URL="https://llm.example.com/v1"
export OPENAI_API_KEY="your-api-key"
export OPENAI_MODEL="your-model-id"
hach
```

A local server with no authentication needs no API key and no OpenRouter credentials:

```bash
hach --provider openai-compatible --base-url http://localhost:8080/v1 --model local-model
```

You can also set the provider and API root for a project in `.hach/settings.json`:

```json
{
  "llm_provider": "openai-compatible",
  "llm_base_url": "http://localhost:8080/v1",
  "model": "local-model"
}
```

Plain `http://` URLs are unencrypted. Use them only for servers on your own machine or a network you trust.

Set the reasoning effort for one session with `hach --effort high` (or `hach --effort=high`). The flag overrides `effort_level` in settings. If neither is set, the session uses `medium`. Supported values are `max`, `xhigh`, `high`, `medium`, `low`, `minimal`, `none`, and `auto`.

Use `--effort auto` or set `"effort_level": "auto"` to omit the reasoning field and use the provider's default. The `/goal` judge is separate: set `CLAUDE_CODE_GOAL_REASONING_EFFORT=none` if its model does not accept reasoning effort. If an API rejects the value, Hach reports the error without retrying the request.

Compatible APIs often do not report a cost. When the cost is missing, the terminal UI's `/cost` report says so and does not show an estimate.

### Session goals

Use `/goal <condition>` when Hach should keep working until there is evidence that a condition holds. Setting a goal starts work immediately and replaces any previous goal. A separate, tool-free model call checks the transcript after each completed turn. If something is missing, its reason becomes the next turn's instructions. An achieved or impossible goal stops automatically.

- `/goal` shows the active condition, elapsed time, judged turns, token usage and last check. `/goal clear` stops it early; `stop`, `off`, `reset`, `none` and `cancel` are aliases. Conditions are limited to 4,000 UTF-16 code units.
- Eight consecutive not-met checks without tool use pause the loop. Set `CLAUDE_CODE_STOP_HOOK_BLOCK_CAP` to change that number (`0` disables the cap). An interrupt or an evaluator error also leaves the goal set. Your next ordinary prompt continues it.
- `hach --print '/goal all tests pass'` runs the same loop. Goal notices go to stderr; stdout retains the requested text or JSON format. Use `--continue`, `--resume`, or `--session-id` to inspect, clear or continue a saved goal. Only active goals are restored; their timer, turn count and token counters restart.
- The judge defaults to the session model with medium reasoning effort, independent of the session effort. Set `CLAUDE_CODE_GOAL_REASONING_EFFORT=none` to omit reasoning effort. `ANTHROPIC_DEFAULT_HAIKU_MODEL`, `CLAUDE_CODE_GOAL_PROVIDER`, and `CLAUDE_CODE_GOAL_REASONING_EFFORT` configure the judge separately. Hach supports its OpenRouter and OpenAI-compatible inference connections, not Pi's provider registry.

If `/goal` asks for workspace approval, review the project configuration and run `hach goal trust` from that directory in a trusted shell. Restart Hach with your usual provider and model. Approval is saved for that directory alone. Run `hach goal untrust` there to remove it.

See [goal trust and hook policy](docs/goal-trust.md) for workspaces with project configuration. Pi's background check-ins are for live subagents. Hach has no asynchronous subagent lifecycle; ordinary background shell tasks are not subagents.

### Automatic context compaction

Run `hach --autocompact 150k` to shorten conversation history when a model response reaches 150,000 context tokens. This works in the TUI, with `--slimline`, and in headless runs. The flag accepts ASCII decimal digits with an optional case-insensitive `k` (1,000) or `m` (1,000,000) suffix. The value must be positive and fit a signed machine integer.

The flag overrides `auto_compact_limit`, a positive integer token count in `settings.json`. Compaction is off when the flag is absent and the setting is absent or non-positive.

After each successful main-model response and its tool batch, Hach compares that response's reported total tokens (prompt plus completion) with the threshold. Missing usage skips the check. Session totals and goal evaluator usage do not trigger compaction.

At or above the threshold, Hach applies these rules in transcript order, preserving each retained message's role.

- Every system message and goal notice stays in full, wherever it appears.
- Across the whole conversation, Hach keeps the five most recent assistant messages that called tools, with all their calls and results. It omits earlier tool batches, including their assistant commentary. For each retained result longer than 4,096 characters, it keeps the first and last 1,024 characters with an omission marker between them. Call arguments and result IDs stay intact. If removing a reply would leave consecutive requests, Hach inserts a short assistant message marking the omission.
- A turn begins with a user prompt or with goal evaluator guidance and runs until the next such message. Hach keeps the opening turn, the three most recent turns, the turn that began with the latest user prompt, and any turn containing a retained tool batch. It omits requests and replies from other turns.
- The latest user prompt and the current turn's text stay in full, including the final answer. In retained earlier turns, Hach shortens other user, guidance, or assistant text longer than 2,048 characters to its first and last 512 characters with an omission marker between them. The same text rule applies to messages before the first turn. If there are no turns, Hach treats those messages as current.

Later requests and resumed sessions use the shortened history. During an active goal run, the next model request sees fresh tool results in full. Each goal check uses the raw tool results from that run, subject to the evaluator's transcript limits. The saved history uses the compacted results. The live TUI shows the original tool output. Manual `/compact` selects the last four display cards, including interrupted turns. Each retained tool card supplies its own model context, including completed `PostToolUse` context and any shortening applied to that occurrence by automatic compaction. Compaction makes no extra model requests. The threshold triggers compaction after a response, so both the first request and later requests using compacted history can exceed it.

### Spending limits

`--max-budget-usd` (or `max_budget_usd` in settings) is a best-effort limit, not a hard cap:

- A limit of zero stops Hach before its first model request.
- Hach checks the limit before each request, using the costs the API has reported so far. A single request can therefore take the total past the limit. A final answer that crosses the limit still completes normally.
- A request whose cost the API does not report adds nothing to the total. With such an API, a positive limit cannot bound what you spend.
- Goal-evaluation requests count toward the total. If the answer has already reached the limit, Hach pauses before paying for a goal check.

## Development and testing

Exploratory feedback: [2026-12-05 iTerm2 TUI demo](docs/exploratory-testing/2026-12-05-iterm-tui-demo.md), [2026-12-05 CLI/TUI/exec reliability](docs/exploratory-testing/2026-12-05-cli-tui-exec-reliability.md), [2026-11-06 headless reliability and permissions](docs/exploratory-testing/2026-11-06-headless-reliability.md), [2026-10-24 CLI coding, workspaces, and session reliability](docs/exploratory-testing/2026-10-24-cli-reliability.md) and [2026-10-29 workspaces and session recovery](docs/exploratory-testing/2026-10-29-cli-reliability.md).

Fleet shares an 8-core macOS host with other repositories. Run only one Hach test or fuzz campaign at a time. The standard test command is `cabal test hach:test:hach-test --test-show-details=always`.

The `hach` and `hach-integration-test` executables use the threaded RTS and default to `-N`. Set `GHCRTS=-N2` when you run those executables locally to limit them to two capabilities. Do not export `GHCRTS=-N2` for `hach-test` unless that test suite is first built with `-threaded`; the current test binary rejects `-N2`.

Limit local Hach containers to two CPUs and 2 GiB of memory. For example:

```bash
docker run --cpus=2 --memory=2g -it --rm -v "$(pwd)":/workspace hach:dev
```
