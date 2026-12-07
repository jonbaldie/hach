# Record a development run's outcome

Run `scripts/hach-dev` with the same options you give `hach`:

```sh
scripts/hach-dev --version
```

The launcher uses `hach` on `PATH`. To run the executable you built locally, set its path:

```sh
HACH_DEV_BIN="$(cabal list-bin exe:hach)" scripts/hach-dev
```

The launcher passes through Hach's arguments, working directory, environment, and terminal streams. It does not save prompts, arguments, or output.

Each run creates one private JSONL file under `$XDG_STATE_HOME/hach/dev-runs`. If `XDG_STATE_HOME` is unset or relative, it uses `~/.local/state/hach/dev-runs`. The file has mode `0600`. A `start` event records the UTC time and executable path. A `result` event records the UTC time and one outcome: `exit` with the process exit code, `signal` with the raw signal number, or `launch_error` with the operating system error number. The launcher flushes and syncs each event.

The launcher returns Hach's exit code, or `128 + signal` when a signal stops Hach. An exit code alone does not tell you whether Hach reported an ordinary error or an uncaught exception. Read Hach's terminal output for that distinction.

If the launcher cannot write the log, it still runs Hach. It tries to warn on stderr, but does not wait indefinitely if stderr is blocked. A missing executable returns `127` and records `launch_error` when the log is writable.

Terminal Ctrl-C still reaches Hach. If something kills the launcher itself, Hach may keep running and the log may have only a `start` event. A missing `result` does not prove Hach crashed.

To replay the tests against a local build, run:

```sh
python3 scripts/test-hach-dev.py "$(cabal list-bin exe:hach)" -v
```
