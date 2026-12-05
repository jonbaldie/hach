# 2026-12-05 CLI / TUI / exec reliability

**Journey/Scope:** Exploratory feedback for CLI, TUI, exec, worktree and error-recovery paths
(2026-12-05)

**Product/profile:** Hach 0.1.29.0 from revision
b2bcb5c (Bump 0.1.29 #407, including #405), macOS arm64.
The Cabal-built binary was installed to
`~/.local/bin/hach` as a file copy (SHA-256
a0a1d8dd1680b9c36b084d56ac2a823358cb90c54972446aef628ed16b7a4a1c);
`hach --version` from `/tmp` in a fresh shell reported
0.1.29.0, and `hach --exec "echo smoke-ok"` printed
`smoke-ok` with exit 0. Build/install/hash equality was
re-verified after landing (see `logs/build-install-verify.log`,
generated during the review fix — it confirms the same
SHA for build and installed binaries, Cabal 3.16.1.0 and
GHC 9.12.1, and a fresh smoke pass; `logs/build2.log`
alone does not prove equality). Evidence is in
[`evidence/2026-12-05-cli/`](evidence/2026-12-05-cli/). The
live run used `openai/gpt-5.6-luna` via OpenRouter with
`effort_level: "high"` (a 73-char key loaded only into the
child environment; no key appears in evidence or logs).
**Status:** 0 new confirmed issues. One arg-error
reproduction was linked to existing
[issue #274](https://github.com/jonbaldie/hach/issues/274)
instead of filing a duplicate. One TUI timeout was a driver
fault, re-tested with the tmux harness and rejected. No
confirmed bug was filed. An independent review of the first
publication returned FAIL on evidence gaps (over-claimed
preserved logs, missing build/install log, weak J1 check);
those are corrected here — no PASS is claimed in this text.

## Scratch and environment note

All temporary scripts, fixtures, logs and workspaces were
kept under one scratch directory created with
`mktemp -d "$TMPDIR/et.XXXXXX"` (`…/et.QspHtx`). The
scratch directory was removed after landing; only the
files listed under `evidence/2026-12-05-cli/` survive in
the repo. After the first publication these paragraphs
initially claimed the fleet-TMPDIR diagnostics were
"not preserved" because the original scratch had been
removed; that was corrected by regenerating the failing
run in a fresh scratch directory (`…/et.TWK6P6`) and
publishing its log (see below). The remaining
scratch-only logs (`j2.log`, `j2-revised.log`,
`j2-quit.log`, `j2-quit2.log`, and `scratch-path.txt`)
were not copied out and no longer exist. Deviations,
recorded as required:

- One path probe wrote `/tmp/hach-et-scratch.txt` outside
  the scratch directory. The file was removed immediately,
  the probe was rewritten to `scratch-path.txt` inside the
  scratch directory, and all affected drivers were rerun
  from inside the scratch directory.
- Four further path probes after publication wrote
  `/tmp/et-review-path.txt`, `$TMPDIR/fix-path.txt`,
  `/tmp/et-diag-path.txt`, and `/tmp/et-review3-path.txt`
  (the second to the TMPDIR base, not inside the new
  scratch directory). All were removed immediately; the
  paths are kept inside their scratch directories
  (`et-review.d3mbcY/path.txt`, `et-fix.yV5dCH/path.txt`,
  `et.TWK6P6/path.txt`, `et-review3.b7Hv7Y/path.txt`).
  None of the files contained secrets.
- `cabal build exe:hach --frozen` was attempted first; this
  Cabal does not accept `--frozen` for `build`. The build
  used the checked-in `cabal.project.freeze` with
  `cabal build exe:hach`.
  No dependencies were mutated via symlinks into another
  checkout; build outputs stayed in the workspace; the
  installed binary is a file copy, not a symlink.
- The full test suite was first run with the supplied
  fleet `TMPDIR` (a `drwx------` scratch parent). Ten
  `/goal` examples failed on workspace-trust validation
  (e.g. "/goal is only available in trusted workspaces").
  Re-running the failing subset with the standard macOS
  temp directory passed 12/12, and the full suite then
  passed 1374 examples with 0 failures (2 pending).
  The fleet-`TMPDIR` failure is environmental (trust-store
  parent-permission checks reject the scratch layout),
  not a product failure at this revision. The fleet
  diagnostic was regenerated in a fresh scratch
  directory (same revision, same suite, same 10 `/goal`
  failures, 175.5 s) and is preserved as
  `logs/test-suite-fleet.log` (fail) alongside
  `logs/test-suite-default.log` (pass). Journey evidence
  itself stayed in the scratch directory throughout.
- The first two TUI drivers used stale-screen waits
  (matching text left over from an earlier redraw) and
  submitted the next command while the `/help` overlay was
  still open. Their scratch-only logs were removed at
  cleanup; the preserved record is `evidence/j2-partial.jsonl`
  (first attempt) plus the final driver and logs below.
  The final driver (`drivers/j2_final.py`) uses
  delta-aware waits, closes the overlay with Esc, and
  counts replies by request number. The first `/quit`
  timeouts were a driver timing fault; the tmux replay
  (`drivers/j2_quit3.py`) shows `/quit` exiting correctly
  (see Rejected candidate).

## Existing repetition check

Before filing, open and closed issues were searched for
each observation:

- Argument errors printing plain text under
  `--output-format json` — already open as issue #274
  ("Headless startup failures re-implement the --print
  output rule at each exit; … argument errors still print
  plain text"). This run reproduced it (including with
  `-p --output-format json`) and linked it below instead
  of filing a duplicate.
- Corrupt-session resume — closed issue #285. Re-tested
  for all resume modes; the guards hold, so no new filing.
- Headless denied-write display — closed issue #303.
  Re-tested via denied-command variants; no new signal.
- `/status` Maybe / `/diff` pre-commit — closed issues
  #371 and #372. Both TUI guards were re-verified raw
  and hold.
- Build-profile findings (#404, #397) — the Cabal build
  observed here worked on the installed toolchain; no new
  signal, nothing filed.
- `--exec` SIGTERM process-group kill — PR #406
  (issue #325). Re-tested directly; the fix holds.
- `/quit` / `/exit` alias and Ctrl-Q — no open issue;
  the timeout observed here was the driver's fault and is
  recorded as Rejected, not filed.

## Regression gates

Both regression gates from the project instructions were
run from inside the scratch directory against the freshly
built binary:

```text
GHCRTS=-N2 python3 scripts/test-autocompact-tui.py "$(cabal list-bin exe:hach)"
PASS

GHCRTS=-N2 python3 scripts/repro-goal-interrupt.py "$(cabal list-bin exe:hach)"
PASS
```

Full logs: `logs/regression-autocompact.log`,
`logs/regression-goalinterrupt.log`.

## Journey 1 — live headless coding through the supported interface

From inside the scratch directory, a fresh workspace
`work/j1-live` contained `test_slugify.py` (4 unseen
tests) and a `slugify.py` stub raising
`NotImplementedError`. Baseline: all 4 tests errored.
The agent could freely edit files and run commands
(`--permission-mode dontAsk`, `--max-budget-usd 1`,
`--max-turns 10`, `--effort high` via isolated settings):

```text
hach --no-tui --print --output-format json --provider openrouter \
  --model openai/gpt-5.6-luna --max-budget-usd 1 --max-turns 10 \
  --permission-mode dontAsk "<slug task>"
```

Result: exit 0 in about 9 s; the agent implemented
NFKD-based ASCII slugification and the independent
`python3 -m unittest -v` run passed 4/4. The driver's
test-file check was weak (non-empty only, no byte/hash
comparison), so "the test file was untouched by the
agent" is not byte-proven — the evidenced claim is only
that the passing run used the 4-test file the driver
wrote. Variation: `--continue` with "What
codeword was in my previous request?" returned the exact
marker `lantern-cedar-842` from the previous request
(1 line, exit 0, no codeword in the prompt). Evidence:
`drivers/j1_live.py`, `evidence/j1.jsonl`,
`logs/j1.log`.

## Journey 2 — interactive TUI with the supported fixture

Using the TUI against a local OpenAI-compatible fixture
(isolated `HOME` and `CLAUDE_CONFIG_DIR`, `GHCRTS=-N2`,
PTY 40×130), the final driver exercised the ordinary
path and variations:

- Initial prompt answer displayed; `/status` reported
  `Status: idle | Model: fixture | Turn: 1/∞` with no
  `Maybe` (issue #371 holds, verified raw).
- `/cost` reported `Session Cumulative: 0 tokens` with
  `API Cost: not reported by the endpoint`. The fixture
  in this driver sends no usage, so 0 is the correct
  reading; budget accounting with usage-bearing fixtures
  is covered in Journey 3.
- `/help` opened the `Agent Keyboard Guide` overlay;
  Esc closed it and the prompt returned.
- `/diff` on a staged edit before the first commit
  showed `+after-edit` (issue #372 holds); `/model`
  reported `Current model: fixture`.
- A second prompt produced the second reply, and two
  provider requests were made.
- Batch tools (`read_file` + `run_command`) completed
  with `BATCH-DONE`; `/compact` on a small transcript
  (two live tool pairs, under the four-card threshold)
  left history intact: the follow-up request kept
  `system, assistant, tool, tool, assistant, user` with
  both tool results, `BATCH-DONE` and `FOLLOWUP-OK`
  present. The large-transcript compaction gate is
  covered by the regression script above.
- `/quit` (separate tmux replay): after the ready
  state, the pane exits (`pane_dead` 1, `q3-exit` in
  `evidence/j2.jsonl`). An earlier immediate check in the
  same file (`tmux-quit-dead dead=0`) read the pane
  before the exit landed; the proper wait then observed
  the exit. Evidence: `drivers/j2_final.py`,
  `drivers/j2_quit3.py`, `evidence/j2.jsonl`,
  `logs/j2-final.log`, `logs/j2-quit3.log`,
  `evidence/help.txt`.

## Journey 3 — exec, worktree, and error recovery

All runs used the supported CLI against a local fixture
with isolated `HOME`/`CLAUDE_CONFIG_DIR` and the
`GHCRTS=-N2` limit. In a workspace named
`repo space café`:

- `--exec` preserved stdout (`out`), stderr (`err`) and
  exit code 7 on the first run, and kept `--init` on a
  second call. Worktree create/reopen kept the edit and
  the root working directory.
- `../escape` returned a JSON error with exit 1 and no
  escape. `--exec-timeout` values `0`, `-1`, `abc`,
  `604801`, `1.5` each exited 1 with the documented
  range message.
- `--exec-timeout 1` killed `(touch heartbeat.txt;
  sleep 30) & wait` in about 1.1 s with zero surviving
  `sleep` processes (the documented first step is true:
  the heartbeat file existed).
- A bogus flag (`--bogus-flag-xyz`) exited 1 with
  `Argument error: …` in plain text, also under
  `-p --output-format json`. Linked to issue #274;
  nothing new filed.
- `--max-budget-usd 0` exited 1 with a JSON `max_budget`
  error and zero provider requests; a positive budget
  succeeded with one request. A run against a fixture
  returning HTTP 503 exited 1 with the outage error and
  no partial answer; a subsequent run with the fixture
  healthy succeeded. `--continue` recalled the
  marker `cedar-842` in the next request (1 request).
- Corrupt transcripts (`not-json` and valid JSON with an
  invalid message): `--continue` (twice), `--resume`,
  and `--session-id` each exited 1 with a session load
  error, zero provider requests, and the transcript
  file preserved byte-for-byte.
- SIGTERM (separate driver): `hach --exec "sleep 47"`
  had `sleep 47` children before the signal; after
  SIGTERM it exited `-15` immediately with zero
  survivors (PR #406 holds). One early "survivor"
  report was own-shell self-matching (`sleep 30` from
  the checking command line) and was repaired with a
  unique `sleep 47` pattern. Evidence:
  `drivers/j3_exec.py`, `drivers/j3_sigterm.py`,
  `drivers/j3_supplemental.py`, `evidence/j3.jsonl`,
  `logs/j3.log`, `logs/j3-sigterm.log`.

## Candidates and filing decisions

### Confirmed issues — none new

No new product behavior was confirmed as a bug in this
run. The one reproducible product discrepancy (plain-text
argument errors under `--output-format json`) is already
tracked as issue #274; this report links it rather than
re-filing. All re-verified closed-issue guards (#285,
#371, #372, #406) held on the fresh build.

### Rejected candidate — `/quit` timeout (driver fault)

*Observation:* two PTY drivers timed out waiting for
the process to exit after sending `/quit`. *Repair and
replay:* the tmux harness used by the project's own
regression scripts (wait for the ready state, submit
`/quit`, wait for `pane_dead` 1) shows `/quit` exiting
correctly. *Disposition:* Rejected as a Hach bug; the
PTY timeouts were driver timing faults (submitting
before the ready marker / stale-screen matching). No
issue filed. Evidence: `evidence/j2.jsonl` (`quit-exit`
and `quit-exit-v2` timeouts, then `q3-exit dead=1`) and
`logs/j2-quit3.log`; the earlier PTY-driver logs
(`j2-quit.log`, `j2-quit2.log`) were scratch-only and
removed at cleanup.

No filing was blocked by tracker permissions: `gh issue
list` and `gh run list` were readable throughout, and
the tracker was consulted before every candidate.

## Test suite

On the verified revision, the standard suite passed:

```text
cabal test hach:test:hach-test --test-show-details=always -j2
1374 examples, 0 failures, 2 pending (149.7 s, default TMPDIR)
```

Under the fleet scratch `TMPDIR` the same run showed
1374 examples with 10 failures, all in `/goal`
trust-validation examples (workspace trust / goal trust
store). The failing subset passes 12/12 with the
standard temp directory. Both full logs are published:
`logs/test-suite-default.log` (pass: 149.7 s) and
`logs/test-suite-fleet.log` (fail: 175.5 s, the same 10
`/goal` failures regenerated in the fresh scratch
directory `et.TWK6P6`, since the original fleet log had
been removed with the first scratch). The machine's
performance was steady throughout (single suite run at
a time); no resource pressure was observed.

## Candidates considered and skipped

No bug was confirmed, so no confirmation loop was
needed. The arg-error candidate (issue #274) needs no
new confirmation: it is the known open behavior,
reproduced twice in two flag positions. No candidate
was confirmed-and-unreproducible; the `/quit`
candidate was observable only through the repaired
harness that disproves it.

## Unresolved observations

None. Both candidate signals (arg-error text,
`/quit` timeout) are dispositioned above: linked and
rejected respectively.

## Blocked or unexplored areas

- Live agent-driven worktree merge/conflict resolution
  (beyond the supported create/reopen path) was not
  exercised with a live model.
- `/goal` trust-store hardening beyond the raw
  validation checks was not independently retried; the
  suite plus the subset replays cover it.
- TUI interactions beyond the fixture (approval
  dialogs under `acceptEdits`, permission modal
  traversal, scrollback search) were not explored.
- Provider token accounting for real models is limited
  to the budget gate and the no-usage `/cost` reading
  above; large-transcript token compaction is covered
  by the project's regression script rather than a
  live run.

## Performance observations

The full suite (`-j2`) ran in about 150 s (default
temp) and 180 s (fleet temp). No test or fuzz campaign
was left running; all Hach executables were run with
`GHCRTS=-N2`. The live coding journey completed in
about 9 s on the budgeted headless run.
