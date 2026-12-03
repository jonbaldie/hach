# Interrupt a goal between inference requests

**Build under test:** `47d0455`, macOS arm64. Each journey used a fresh home and workspace, the real CLI or a real pseudo-terminal, and a loopback OpenAI-compatible endpoint. The endpoint controlled when a reply arrived; the evidence was what Hach sent on the next request, not whether a scripted model claimed success.

## Counterexample: the goal outlived its evidence ([#336](https://github.com/jonbaldie/hach/issues/336))

1. Submit `/goal produce a receipt`. Have the agent answer `Signed receipt 741-K`. Wait until that answer appears in the tool-free judge request, but don't answer it.
2. Interrupt with SIGINT. `--print --continue /goal` still reports the original condition and makes no request.
3. Resume with `--print --continue 'confirm the receipt'`. The agent request **omits** the receipt. On the fixed build it contains the exact answer once, and the next judge can see it too.

Moving the interruption isolates the cause:

| Pending request | Already observed on the wire | Baseline resume | Fixed resume |
| --- | --- | --- | --- |
| Judge | Assistant's receipt | Answer lost | Answer retained |
| Agent after `read_file` | Paired tool call and real file content | Exchange lost | Both retained |
| Automatic agent follow-up | Answer and judge's not-met reason | Both lost | Both retained |
| TUI automatic follow-up, then Esc and quit | Answer and not-met reason | Both lost | Both retained |

Headless saved at activation and normal completion but not between requests. The TUI did not save the canonical follow-up transcript before starting that request either. Merely restoring the condition, or displaying a notice, did not restore the evidence. The fix saves the transcript and billed spend before handing control back to inference. Guidance is stored as an evaluator notice, not an unanswered human prompt that session cleanup would discard.

**Replays:** `python3 scripts/repro-goal-interrupt.py "$(cabal list-bin exe:hach)"` and the `InferenceTuiSpec` example “resumes with the completed answer and evaluator guidance”. These checkpoints do not make the session a transaction across process death *during* a filesystem write, or across concurrent writers.

## Counterexample: inference outlived a failed save ([#337](https://github.com/jonbaldie/hach/issues/337))

Make only the test session directory and its files read-only while the first judge is pending, then return a not-met verdict. The first checkpoint implementation (`6044a67`) logged the write failure but made two more inference requests and announced achievement. The failure exit alone hid the bug. The writer had caught the error and returned success to the loop.

`python3 scripts/repro-goal-save-error.py "$(cabal list-bin exe:hach)"` now sees **two requests, not four**, a nonzero exit, and no achievement. Restoring write access and running `--continue` retrieves the previous goal and receipt. The fixture needs an unprivileged user. Staging both files before publication avoids truncating the previous transcript on an ordinary write failure; it is not a multi-file power-loss guarantee.

## Counterexample: Linux status depended on the shell locale ([#342](https://github.com/jonbaldie/hach/issues/342))

The Linux checkpoint replay stopped at the status assertion even though the write failure had correctly stopped inference. Against the same saved ASCII condition, the Linux `47d0455` executable exited 0 under `LC_ALL=C.UTF-8` but exited 1 under `LC_ALL=C`, printing only the beginning of the status. GHC could not encode Hach's own `·` separator on stdout. Headless output now uses UTF-8; the replay explicitly selects the C locale and checks the complete token field.

## Counterexample: clearing a goal during reconnect ([#344](https://github.com/jonbaldie/hach/issues/344))

After integrating the TUI’s OpenRouter retry, the fixture dropped the connection on an automatic follow-up. During the retry notice, Tab → `/goal clear` visibly retired the goal, but the fixture still received the old request again. After the fix, the next captured request is the user's independent inquiry, with the original answer but no retired guidance. Ordinary tool-turn reconnection still retries once.

## Other negative journeys

- A 2,000-astral-character condition (4,000 UTF-16 units) was accepted. A malformed judge reply left it active. Appending one ASCII character to the condition was rejected before inference and left the original condition intact.
- With cap 2, four successive not-met checks (no tool, executed read, no tool, no tool) paused only on the fourth check. The read returned the fixture file; none of the four judges had tools.
- With cap 0 and `--max-turns 4`, four no-tool checks ran and the turn limit stopped the run with the goal still active. Resuming under cap 1 paused after one no-tool check. An impossible verdict then exited nonzero and the next process found no active goal.

## What the cap guarantees

Run `lean verification/GoalProgress.lean` with Lean 4.36.0 (standard library only). The [model](../../verification/GoalProgress.lean) projects the active Haskell loop onto its progress counter; it is not a proof about Haskell IO or persistence.

For any positive cap and any trace, a running streak stays below the cap. Without an intervening tool or another limit, exactly `cap - currentStreak` further not-met checks pause the run. Execution resets the streak. A new submission starts at zero. **This is not a termination guarantee:** a trace that executes a tool before every not-met check can continue for arbitrarily many checks if no other limit fires. Use an independent turn or spending limit when a bounded run matters.
