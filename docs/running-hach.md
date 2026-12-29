# Running Hach

## Install on Linux x86-64

New Linux release builds target Ubuntu 24.04 with glibc 2.39 and an x86-64-v2 CPU. Archives from 0.1.39 and earlier were not built against this baseline.

Download the `linux_amd64.tar.gz` archive and `checksums.txt` from the same [Hach release](https://github.com/jonbaldie/hach/releases/latest) into an empty directory. From that directory, check the archive before installing:

```sh
sha256sum --check --ignore-missing checksums.txt && tar -xzf hach_*_linux_amd64.tar.gz hach && install -Dm755 hach "$HOME/.local/bin/hach"
export PATH="$HOME/.local/bin:$PATH"
hach --version
```

If `~/.local/bin` is not normally on your `PATH`, add it in your shell startup file too.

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

You can now run `hach` from the project you want to work on. To try an unsupported compiler, copy `cabal.project` to `cabal.source.project` and pass `--project-file=cabal.source.project` to Cabal. This keeps the project constraints but resolves dependencies without the release freeze.

If a local build stops unexpectedly, [record the exit with `hach-dev`](development/hach-dev.md).

## Test and edit Hach in Docker

Follow the [development quickstart](../README.md#develop-hach-in-docker) to build `hach:dev`. If your sandbox has no interactive terminal, check the image from the host with this command.

```sh
docker run --rm --cpus=2 --memory=2g -e GHCRTS=-N2 hach:dev hach --version
```

Inside the development shell, verify the build and run the test suite. Neither step needs an API key.

```sh
cabal build all --offline
cabal test hach:test:hach-test --offline --test-show-details=always
```

The development image uses two Cabal jobs and disables compiler optimization to speed up builds. Use a release build for performance measurements.

On an unchanged checkout, Cabal reports `Up to date`. The test that creates a directory owned by another user requires root and stays pending.

To keep edits on the host, mount your checkout when you start the shell. The container user (UID 1000) needs write access to the files you edit. Run this command from the Hach repository root on the host.

```sh
docker run --rm --cpus=2 --memory=2g -it -v "$PWD":/workspace hach:dev
```

Docker keeps Linux build output in a separate volume at `/workspace/dist-newstyle` and removes it on exit. After a source edit, run `cabal build all --offline` to update `hach`.

## Run in Docker

To use Hach in another project, build the runtime image from the Hach checkout.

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

## Storage and recovery

`TodoWrite` saves the checklist in `.claude/todos.json` in the active workspace. `TaskList` and `/tasks` read it from there. Use a real `.claude` directory and a regular `todos.json` file. Hach does not follow symlinks at either location.

Hach saves transcripts under `~/.hach/sessions/<workspace-key>/`. The key depends on the workspace's canonical path and filesystem identity. A symlink to the same directory shares its sessions; moving or replacing the directory can give it a different key. Use `hach --continue` for the latest session or `hach --session-id ID` for a particular one. Grok Build does not support saved-session resume.

If Hach cannot find a matching home session, it also looks in the workspace's legacy `.agents/sessions/` or `.agent/sessions/` directories. A legacy transcript can be older than your latest session. New checkpoints go to the home store. To remove a workspace's history, close Hach, remove its workspace-key directory, and check for legacy copies.

OpenRouter and ChatGPT logins are stored in owner-only files under `~/.hach/auth/`, not an OS keychain. Older logins can also exist directly under your home directory. When `HOME` differs from your OS account home, Hach skips saved credentials. An OpenRouter key from the process environment or project's `.env` takes precedence over a saved key. The saved key works only with the default OpenRouter endpoint.

On builds with `hach auth logout`, run `hach auth logout PROVIDER` to sign out, or use `/logout` in the terminal UI. For OpenRouter and ChatGPT this removes saved credentials, including legacy files. It does not unset environment or `.env` keys. Grok signs out of its Hach-specific home. For Antigravity, complete `/logout` in the `agy` terminal Hach opens; that signs out the shared Antigravity account.

## Tool profiles

- `hach` offers the model only Bash and asks it to read project instructions through Bash. `--slimline` is an alias for this default. Bash uses the `run_command` permission rule and the usual hooks. This profile is not a shell sandbox.
- `hach --extended` restores the former default: the full tool set and project instructions in the prompt. Use it if your workflow depends on named tools such as `write_file` or on automatic instruction loading.

In the extended profile, `WebFetch` requires command-style permission approval. It accepts only HTTP/HTTPS destinations with public addresses, validates every resolved address and redirect destination, pins the validated connection, and refuses private, loopback, link-local, metadata, and equivalent IPv6 destinations.

The last profile flag wins. The profile applies to the current invocation, including resumed sessions. Grok Build and Antigravity manage their own tools and reject both flags.

When upgrading:

- Use `hach --extended --permission-mode plan` if the model needs to read workspace files. Plan mode blocks Bash, even for reads.
- `acceptEdits` and `auto` do not grant Bash permission to edit files. Bash needs command approval or a matching `run_command` allow rule.
- Rules and hooks for named file tools, such as `read_file` and `write_file`, do not apply to commands that read or write files. If you rely on those rules or hooks, keep using `--extended` and review your `run_command` policy.

### Ask for an independent review

In `--extended` mode, the main model can call `critic` when it needs a second opinion. To try it, run the following command in your workspace.

```sh
hach --extended "Review my changes. Ask the critic to check the edge cases."
```

The Critic reads a transcript and returns one text reply. It cannot open files or run commands. The main model decides when to ask and how to act on the feedback. A review does not stop a `/goal` run or replace a hook.

By default, the Critic uses the current provider, model, and reasoning effort. Use `--critic-model` and `--critic-effort` to override them. To use a separate provider, set `--critic-provider` to `openrouter`, `openai-compatible`, `opencode-go`, or `chatgpt`. Configure that provider's credentials separately. For a custom API root, use `--critic-base-url` where the provider supports it.

You can also set `HACH_CRITIC_PROVIDER`, `HACH_CRITIC_MODEL`, `HACH_CRITIC_EFFORT`, and `HACH_CRITIC_BASE_URL`. The matching fields under `critic` in `settings.json` are `provider`, `model`, `effort_level`, and `base_url`. Hach rejects custom Critic URLs from workspace settings and `.env`, and ignores a Critic provider set there until you [approve the workspace](goal-trust.md#configuration-that-needs-approval).

Choose a provider you trust with the conversation. The transcript can include prompts and tool output from before compaction, subject to the [review limits](adr/0004-critic-tool-single-shot-review.md). Reported review costs count toward `--max-budget-usd`.

## Configure `/goal`

Set these variables in the shell that starts Hach, not in the workspace's `.env` file. Hach ignores the old names.

| Variable | Replaces | What it controls |
| --- | --- | --- |
| `HACH_GOAL_EVALUATOR_PROVIDER` | `CLAUDE_CODE_GOAL_PROVIDER` | Provider that checks whether the goal is met. |
| `HACH_GOAL_EVALUATOR_MODEL` | `ANTHROPIC_DEFAULT_HAIKU_MODEL` | Model that checks the goal. |
| `HACH_GOAL_EVALUATOR_EFFORT` | `CLAUDE_CODE_GOAL_REASONING_EFFORT` | Reasoning effort for the check. |
| `HACH_GOAL_NO_PROGRESS_LIMIT` | `CLAUDE_CODE_STOP_HOOK_BLOCK_CAP` | Consecutive turns without tool use before Hach pauses an unmet goal. The default is 8. Set `0` to disable this pause. |

The evaluator receives the conversation transcript. Choose a provider you trust with that data. ChatGPT sessions always use the session provider and model for goal checks.

[Workspace approval](goal-trust.md) still uses `HACH_GOAL_TRUST`.

## Long sessions and scripts

- `hach --no-tui "TASK"` runs without the terminal UI. `hach --print "TASK"` prints the final answer; add `--output-format json` for JSON.
- `hach --exec "COMMAND"` runs a shell command directly. It does not start the agent or load its settings files. Its default timeout is 60 seconds. Set `--exec-timeout SECONDS` for a longer command (up to 604800 seconds). This option does not change agent tool timeouts.

These options apply when Hach runs tools. Grok Build and Antigravity reject them.

- `hach --autocompact 150k` shortens conversation history after a response reports at least 150,000 tokens. Later requests and resumed sessions use the shortened history. This is not an upper bound on request size. Automatic compaction is off unless configured.
- `hach --max-budget-usd AMOUNT` checks reported cost before each request, including `/goal` checks. A single request can exceed the remaining budget. A positive limit cannot bound spending when the provider omits cost.
- Without a configured model, OpenCode Go prefers `muse-ember-1.1-free` when the catalog confirms it is a free chat model with tool support and training disabled. Hach uses another qualifying model if needed or fails before sending a prompt. Other authenticated providers use the first model in their catalog. An explicit model takes precedence and does not fall back. Keyless OpenAI-compatible endpoints still require a configured model. For automatic discovery at a custom compatible endpoint, set its URL in your shell, user settings, or `--base-url`. A project cannot redirect that credentialed lookup.
- `hach --effort auto` uses the provider's default reasoning effort. Without an override, Hach leaves effort to OpenCode Go. Other new sessions use `medium` unless the discovered model advertises only other levels. Use `/effort` to change the level on models that offer a choice.

## Update Hach

For Homebrew, run `brew upgrade hach`. If `hach --help` lists `hach update`, that command updates either a Homebrew or a standalone install to the latest stable release. For standalone installs, Hach verifies the checksum before replacing the running executable. You must own that file and be able to write to its directory.
