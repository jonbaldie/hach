# Long-session TUI measurements (#398–401)

These are paired comparisons of `b864b76` and the respective single-change builds, not four cumulative speedups. Apple M3, Darwin arm64, GHC 9.12.1, `-O2`, `GHCRTS=-N2`. The workloads send input through tmux and observe terminal output, not physical screen paint. Provider responses and session histories are fixtures.

| Public interaction | Fixture sizes | Baseline median (ms) | Candidate median (ms) |
|---|---|---:|---:|
| Cold scroll into history | 100 / 1,000 / 4,000 transcript items | 8.36 / 40.68 / 156.18 | 6.89 / 6.76 / 7.02 |
| Redraw on tool start while browsing | same | 9.31 / 71.36 / 287.43 | 5.61 / 4.59 / 4.58 |
| Echo the last character of a burst | 512 / 1,024 / 2,048 / 4,096 characters | 116 / 282 / 759 / 2,288 | 96 / 186 / 364 / 728 |
| Echo a key during a checkpoint | 32 / 256 / 1,024 saved turns | 12.89 / 13.15 / 29.95 | 12.26 / 13.10 / 13.63 |
| First Up in prompt recall | 6 / 100 / 1,000 / 4,000 entries | 0.32 / 0.34 / 5.23 / 65.35 | 0.33 / 0.34 / 0.34 / 0.36 |

- **Scrollback:** Six trials per size. At 4,000 items, cold-entry ranges were 150.05–162.12 ms and 6.70–7.21 ms. The window limits the number of transcript items laid out; an individual very tall card still takes work to render.
- **Draft:** Six trials in a 90×24 pane. The fixture checked the submitted bytes. At 4,096 characters, single-key p95 ranges overlapped (9.89–11.41 vs. 9.64–11.69 ms). This is a burst improvement, not evidence that isolated keys are faster.
- **Checkpoint:** Five trials per size. At 1,024 turns the typed key appeared before snapshot publication in 0/5 baseline runs and 5/5 candidate runs. A separate diagnostic build timed worker acknowledgement: 27.53 vs. 28.27 ms median at that size. Evaluation still waits for publication. Moving the write did not make the disk faster.
- **Recall:** Five fresh sessions per size. At 4,000 entries the first-Up ranges were 59.32–69.46 vs. 0.30–0.39 ms; warm Up/Down ranges overlapped. Relative to a seed-only run, the post-seeding commands allocated approximately 655 MB vs. 8 MB at 4,000 entries (one RTS sample per condition, includes redraws). No entries were dropped.

## Checkpoint write amplification

A 536-byte transcript addition still published an 8,693,516-byte snapshot at 1,024 turns. Incremental writes are a separate storage change, not part of the UI fix. An append-only tail would suit ordinary additions, but compaction or history replacement needs an atomic full snapshot and a safe way to invalidate the old tail. Crash recovery, save failures and concurrent resume must be tested before changing that contract.

## Repeat the comparisons

Build baseline and candidate with `cabal build -j2 -O2 exe:hach` in separate worktrees. Pass their absolute executable paths to these scripts from the candidate checkout:

```sh
python3 scripts/bench-tui-scrollback.py "$before" "$after" --rounds 6
python3 scripts/bench-tui-draft.py "$before" "$after" --runs 6 --verify-editing
python3 scripts/bench-goal-checkpoint-tui.py "$before" "$after" --trials 5
python3 scripts/bench-goal-checkpoint-tui.py "$after" --verify
python3 scripts/bench-prompt-recall.py "$before" "$after" --trials 5
python3 scripts/repro-tui-scroll.py "$after"
```
