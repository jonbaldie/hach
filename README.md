# Hach

Hach is a terminal coding assistant written in Haskell. Start it in a project directory and ask a question about the code, or ask it to make a change. The transcript shows which files it reads, which tools it calls, and what they return.

## Run your first session

**Upgrading from 0.1.26 or earlier?** [Move your permission rules and hooks](#configuration) before installing. Hach no longer reads them from `.claude` or `.agents` settings.

On macOS, install with Homebrew:

```sh
brew install jonbaldie/tap/hach
```

For Linux x86-64, [install the release binary](docs/running-hach.md#install-on-linux-x86-64). You can also [build from source](docs/running-hach.md#build-from-source) or [run Hach in Docker](docs/running-hach.md#run-in-docker). To work on Hach itself, [open a development shell](#develop-hach-in-docker).

Open a terminal in the repository you want to explore. For the default provider, OpenRouter, enter your API key at the hidden login prompt.

```sh
hach auth login openrouter
hach "Where do the tests for this project live, and how do I run them?"
```

Hach opens an interactive session with the first model in the OpenRouter catalog and `medium` reasoning effort. Use `/model` or `/effort` to change either for the session. Read its answer, then type a follow-up. Hach offers the model only Bash by default. With the default permissions, it asks before running commands, including reads. Use `hach --extended` for the former default: all Hach tools and project instructions loaded at startup. See [tool profiles](docs/running-hach.md#tool-profiles). Use `/diff` to inspect changes in a Git workspace. Enter `/quit` to exit.

## Develop Hach in Docker

You need the Hach source tree, Docker with BuildKit for Linux AMD64 or ARM64, and internet access. Run these commands from the directory that contains `dev.Dockerfile`. The first build takes several minutes to download the Haskell tools and compile Hach and its tests.

```sh
docker build -f dev.Dockerfile -t hach:dev .
docker run --rm --cpus=2 --memory=2g -it hach:dev
```

Bash opens in `/workspace` with a copy of the source. Run `GHCRTS=-N2 hach --version` to check the build without an API key. Docker discards edits when you exit. See how to [check the build, run tests, or keep your edits](docs/running-hach.md#test-and-edit-hach-in-docker).

## Use another provider

You do not need an OpenRouter key for any of these options.

| If you have… | How to start |
| --- | --- |
| An eligible ChatGPT subscription | Run `hach auth login chatgpt` in a local terminal and sign in through the browser. Start with `hach --provider chatgpt`. To pick a different model, use `/model` in the session. |
| An OpenCode Go subscription | Set `OPENCODE_API_KEY` and run `hach --provider opencode-go`. |
| An OpenAI-compatible server | Run `hach --provider openai-compatible --base-url http://localhost:8080/v1 --model MODEL_ID`. Substitute your API root and model. Set `OPENAI_API_KEY` if the server requires a bearer token. Leave `/chat/completions` off the URL. |
| Grok Build | Install the [Grok CLI](https://docs.grok.com/build/overview#install) (`grok`). Run `hach auth login xai`, then `hach --provider xai`. |
| Antigravity | Install the Antigravity CLI (`agy`). Run `hach auth login antigravity`, then `hach --provider antigravity`. |

Grok and Antigravity run their own tools. Hach can relay their approval requests, but its permission rules, hooks, plan mode, and `/goal` do not govern those tools. Hach refuses to start these providers with configured Hach permission rules, hooks, or plan mode. Choose a provider that uses Hach’s tools if you need those controls.

Without a configured model, Hach checks the Go catalog at startup. It prefers `muse-ember-1.1-free` if the catalog still lists it as a free chat model with tool support and training disabled. Otherwise Hach selects another model that meets those criteria or stops before sending a prompt. Hach leaves reasoning effort to the model by default. Use a bare model ID from the [Go model catalog](https://opencode.ai/inference/go/v1/models) with `--model` to choose another model. Set `HACH_PROVIDER=opencode-go` or `"llm_provider": "opencode-go"` in Hach settings to make Go your default. Hach does not read Pi credentials. When resuming with `--continue`, keep Go selected through the same flag or your saved provider settings.

## Work in a project

Once your provider and model are configured, start `hach` from the project directory. Use `hach --permission-mode plan` to block model-requested edits and shell commands when Hach runs the tools. Configured hooks can still run commands.

| To… | Use |
| --- | --- |
| Find a command in the terminal UI | `/help` |
| Change the model for your next turn | `/model` |
| Keep working toward a checkable result | `/goal the tests pass` (see [workspace approval](docs/goal-trust.md) if prompted) |
| Start a fresh conversation in the same window | `/clear` |
| Pick up your last conversation | `hach --continue` from the same workspace (not supported for Grok Build) |
| Print just the final answer for a script | `hach --print "Summarize this repository"` |
| See all command-line options | `hach --help` |

Hach sends prompts and tool results to your selected provider. Saved transcripts under `~/.hach/sessions/` can contain source code and command output. These files and Hach's saved OpenRouter and ChatGPT credentials are private to your user account, **not encrypted**. See [storage, recovery, and sign-out](docs/running-hach.md#storage-and-recovery).

## Configuration

To keep a provider and model across shells, set `llm_provider` and `model` in `~/.config/hach/settings.json`. For example, after signing in to ChatGPT, replace `MODEL_ID` with an ID from `hach auth models chatgpt`:

```json
{
  "llm_provider": "chatgpt",
  "model": "MODEL_ID"
}
```

Set a project default model or provider in `.hach/settings.json` to override your user default. Hach ignores project hooks, permission grants, extra directories, and provider or endpoint choices, including those in `.env`, until you review them and run [`hach goal trust`](docs/goal-trust.md#configuration-that-needs-approval) in that directory. Hach combines permission rules and hooks across settings files. Use `.hach/settings.local.json` for personal project overrides and keep it out of Git. Command-line flags take precedence over environment variables, `.env`, and settings files. Keep API keys out of settings and version control.

**If upgrading from 0.1.26 or earlier**, copy your Hach policy from the settings files you used before. Include `permission_mode`, `permission_rules`, native hooks (such as `pre_tool_use`), and any `disableAllHooks` restriction. Nothing imports them automatically.

| Old location | Hach location |
| --- | --- |
| `~/.claude/settings.json` or `~/.agents/settings.json` (also check `CLAUDE_CONFIG_DIR` if set) | `~/.config/hach/settings.json` |
| `.claude/settings.json` or `.agents/settings.json` | `.hach/settings.json` |
| `.claude/settings.local.json` or `.agents/settings.local.json` | `.hach/settings.local.json` |

Leave Claude-specific rules in Claude's files. If you manage `/goal` restrictions, [move the managed policy](docs/goal-trust.md#hook-restrictions) too. Test a known denied action before resuming work.

[Build, Docker, and runtime reference](docs/running-hach.md) · [Releases](https://github.com/jonbaldie/hach/releases) · [MIT license](LICENSE)
