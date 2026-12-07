# Running Hach

## Install on Linux x86-64

Download the `linux_amd64.tar.gz` archive and `checksums.txt` from the same [Hach release](https://github.com/jonbaldie/hach/releases/latest) into an empty directory. From that directory, check the archive before installing:

```sh
sha256sum --check --ignore-missing checksums.txt && tar -xzf hach_*_linux_amd64.tar.gz hach && install -Dm755 hach "$HOME/.local/bin/hach"
export PATH="$HOME/.local/bin:$PATH"
hach --version
```

If `~/.local/bin` is not normally on your `PATH`, add it in your shell startup file too. Next, [sign in and ask your first question](../README.md#try-it-in-a-project).

## Build from source

The release dependency freeze requires GHC 9.12.1. Install that compiler and Cabal 3.10 or later, then run:

```sh
git clone https://github.com/jonbaldie/hach.git
cd hach
cabal update
cabal build exe:hach
mkdir -p "$HOME/.local/bin"
install -m 755 "$(cabal list-bin exe:hach)" "$HOME/.local/bin/hach"
export PATH="$HOME/.local/bin:$PATH"
hach --version
```

Next, [sign in and ask your first question](../README.md#try-it-in-a-project).

To try an unsupported compiler, copy `cabal.project` to `cabal.source.project` and pass `--project-file=cabal.source.project` to Cabal. This keeps the project constraints but resolves dependencies without the release freeze.

If a local build stops unexpectedly, [record the exit with `hach-dev`](development/hach-dev.md).

## Run in Docker

From the Hach checkout, build the image:

```sh
docker build -t hach .
```

Then switch to the project you want Hach to work on. With `OPENROUTER_API_KEY` and `OPENROUTER_MODEL` set in your shell, run:

```sh
docker run --cpus=2 --memory=2g -it --rm \
  -e OPENROUTER_API_KEY -e OPENROUTER_MODEL \
  -v hach-home:/home/hach -v "$PWD":/workspace hach --provider openrouter
```

The project mount is writable. The named home volume keeps sessions and saved logins after the container exits. Protect that volume like `~/.hach`. Keep the default container user (uid 1000). A bind-mounted home with different ownership or permissions can prevent Hach from saving sessions.

For an OpenAI-compatible server, pass `HACH_PROVIDER=openai-compatible`, `OPENAI_BASE_URL`, `OPENAI_MODEL`, and, if needed, `OPENAI_API_KEY` with `-e`. To reach a server on the host, use `host.docker.internal` instead of `localhost` in the URL. On Linux, add `--add-host=host.docker.internal:host-gateway`. Use HTTPS for remote servers on untrusted networks.

## Use your own provider

You do not need an OpenRouter key for these options. Run the launch command from your project directory, then type your question.

| If you have… | How to start |
| --- | --- |
| An eligible ChatGPT subscription | Run `hach auth login chatgpt` and sign in through the browser. Run `hach auth models chatgpt`, then `hach --provider chatgpt --model MODEL_ID` with an ID from the list. |
| An OpenAI-compatible server | Run `hach --provider openai-compatible --base-url http://localhost:8080/v1 --model MODEL_ID`. Substitute your API root and model. Set `OPENAI_API_KEY` if the server requires a bearer token. Leave `/chat/completions` off the URL. |
| Grok Build | Install the [Grok CLI](https://docs.grok.com/build/overview#install) (`grok`). Run `hach auth login xai`, then `hach --provider xai`. |
| Antigravity | Install the Antigravity CLI (`agy`). Run `hach auth login antigravity`, then `hach --provider antigravity`. |

Grok and Antigravity run their own tools. Hach relays approval requests but cannot enforce its own permission rules, hooks, plan mode, or `/goal` with these providers. Hach refuses to start them with configured Hach permission rules, hooks, or plan mode.

## Save your preferred model

After signing in, set your provider and model in `~/.config/hach/settings.json`. Create the directory and file if they don’t exist. For the [first-session example](../README.md#try-it-in-a-project), use:

```json
{
  "llm_provider": "openrouter",
  "model": "openrouter/free"
}
```

Start `hach` in a project directory. To use a project-specific default, set the provider or model in `.hach/settings.json`. Use `.hach/settings.local.json` for personal project overrides and keep it out of Git. Hach combines permission rules and hooks across settings files. Command-line flags take precedence over environment variables, `.env`, and settings files. Keep API keys out of settings and version control.

## Migrate settings from 0.1.26 or earlier

Before installing a newer Hach, copy your Hach policy from the settings files you used before. Include `permission_mode`, `permission_rules`, native hooks (such as `pre_tool_use`), and any `disableAllHooks` restriction. Nothing imports them automatically.

| Old location | Hach location |
| --- | --- |
| `~/.claude/settings.json` or `~/.agents/settings.json` (also check `CLAUDE_CONFIG_DIR` if set) | `~/.config/hach/settings.json` |
| `.claude/settings.json` or `.agents/settings.json` | `.hach/settings.json` |
| `.claude/settings.local.json` or `.agents/settings.local.json` | `.hach/settings.local.json` |

Leave Claude-specific rules in Claude’s files. If you manage `/goal` restrictions, [move the managed policy](goal-trust.md#hook-restrictions) too. Test a known denied action before resuming work.

## During a session

Type `/help` to find a command, `/model` to change models, or `/clear` to start a fresh conversation. Use `/diff` to inspect changes in a Git project. Use `/goal the tests pass` to keep working toward a checkable result (see [workspace approval](goal-trust.md) if prompted).

To block model-requested edits and shell commands when Hach runs the tools, start with `hach --permission-mode plan`. Configured hooks can still run commands. Run `hach --help` for other command-line options.

## Storage and recovery

Hach sends prompts and tool results to your selected provider. Saved transcripts can contain source code and command output. Transcripts and saved OpenRouter and ChatGPT credentials are private to your user account, **not encrypted**.

Hach saves transcripts under `~/.hach/sessions/<workspace-key>/`. The key depends on the workspace's canonical path and filesystem identity. A symlink to the same directory shares its sessions; moving or replacing the directory can give it a different key. Use `hach --continue` for the latest session or `hach --session-id ID` for a particular one. Grok Build does not support saved-session resume.

If Hach cannot find a matching home session, it also looks in the workspace's legacy `.agents/sessions/` or `.agent/sessions/` directories. A legacy transcript can be older than your latest session. New checkpoints go to the home store. To remove a workspace's history, close Hach, remove its workspace-key directory, and check for legacy copies.

OpenRouter and ChatGPT logins are stored in owner-only files under `~/.hach/auth/`, not an OS keychain. Older logins can also exist directly under your home directory. When `HOME` differs from your OS account home, Hach skips saved credentials. An OpenRouter key from the process environment or project's `.env` takes precedence over a saved key. The saved key works only with the default OpenRouter endpoint.

On builds with `hach auth logout`, run `hach auth logout PROVIDER` to sign out, or use `/logout` in the terminal UI. For OpenRouter and ChatGPT this removes saved credentials, including legacy files. It does not unset environment or `.env` keys. Grok signs out of its Hach-specific home. For Antigravity, complete `/logout` in the `agy` terminal Hach opens; that signs out the shared Antigravity account.

## Long sessions and scripts

- `hach --no-tui "TASK"` runs without the terminal UI. `hach --print "TASK"` prints the final answer; add `--output-format json` for JSON.
- `hach --exec "COMMAND"` runs a shell command directly without starting the agent. Its default timeout is 60 seconds. Set `--exec-timeout SECONDS` for a longer command (up to 604800 seconds). This option does not change agent tool timeouts.

The following options apply when Hach runs tools. Grok Build and Antigravity reject them at startup.

- `hach --slimline` offers the model only Bash and asks it to read project instructions through Bash. The usual command permissions and hooks still apply. This is not a shell sandbox.
- `hach --autocompact 150k` shortens conversation history after a response reports at least 150,000 tokens. Later requests and resumed sessions use the shortened history. This is not an upper bound on request size. Automatic compaction is off unless configured.
- `hach --max-budget-usd AMOUNT` checks reported cost before each request, including `/goal` checks. A single request can exceed the remaining budget. A positive limit cannot bound spending when the provider omits cost.
- `hach --effort auto` uses the provider's default reasoning effort. Without an override, a new session uses `medium`. Use `/effort` to change the level on models that offer a choice.

## Update Hach

For Homebrew, run `brew upgrade hach`. If `hach --help` lists `hach update`, that command updates either a Homebrew or a standalone install to the latest stable release. For standalone installs, Hach verifies the checksum before replacing the running executable. You must own that file and be able to write to its directory.
