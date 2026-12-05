# 2026-12-05 iTerm2 TUI demo pass

**Scope:** Recorded exploratory pass of the TUI in iTerm2: a bug-fix task with approvals, quitting and resuming, and slash commands.

**Build:** Hach 0.1.30.0 (tag `v0.1.30`, `2d4c663`), installed at `~/.local/bin/hach` (SHA-256 `7a76fcc451979526428c389ab8166a40edf342dcbb768768634af29d4e3b28d5`). Running `hach --version` from `/tmp` in a clean environment printed `hach 0.1.30.0`.

**Host:** macOS arm64, iTerm2 3.7.9, tmux 3.7b, asciinema 3.2.1, agg 1.9.0.

**Model:** OpenRouter `openai/gpt-5.6-luna` with project `.hach/settings.json` = `{"effort_level":"high"}`, in the default permission mode. The key was loaded into the child environment only and appears nowhere in the evidence.

**Status:** 6 confirmed bugs, filed as [#434](https://github.com/jonbaldie/hach/issues/434)–[#439](https://github.com/jonbaldie/hach/issues/439). 1 candidate was rejected. 1 candidate was unresolved at the end of the pass and was later confirmed as [#440](https://github.com/jonbaldie/hach/issues/440) during the bug-fix campaign (see [Follow-up](#follow-up-bug-fix-campaign)). Cleanup is complete.

![Resumed transcript in the recording](evidence/2026-12-05-iterm/frame-120.png)

The video is [`demo.mp4`](evidence/2026-12-05-iterm/demo.mp4) (199 s, 1174x784). The same recording is also available as [`demo.gif`](evidence/2026-12-05-iterm/demo.gif) and as a replayable asciinema cast, [`demo.cast`](evidence/2026-12-05-iterm/demo.cast); replay it with `asciinema play demo.cast`.

## How it was recorded

iTerm2 does not have the macOS Screen Recording permission on this host, so `screencapture` failed with "could not create image from display". The pass therefore recorded the terminal's PTY stream instead of its pixels:

1. A real iTerm2 window ran `asciinema rec … -c 'tmux -L hach-et-iterm attach -t demo'`. The cast header records `iTerm2 3.7.9` and that window's theme.
2. A driver typed into the tmux pane at 35 ms per character, then waited for and captured screen states. These captures are in [`text/`](evidence/2026-12-05-iterm/text/).
3. `agg` rendered the cast to GIF, and `ffmpeg` converted the GIF to MP4.

The video is a faithful re-render of the bytes iTerm2 received, but it is not a pixel capture.

Bugs that might depend on tmux (#435) were replayed in a second plain iTerm2 window without tmux, which was driven through AppleScript.

The drivers are in [`drivers/`](evidence/2026-12-05-iterm/drivers/):

- [`drive.py`](evidence/2026-12-05-iterm/drivers/drive.py) types, sends keys, waits, and captures. Each capture is redacted: home becomes `~`, the workspace becomes `/demo`, and keys become `[redacted]`.
- [`teardown.sh`](evidence/2026-12-05-iterm/drivers/teardown.sh) is the cleanup owner.

### Starting state

- The workspace was `mktemp -d /tmp/hach-et-ws.XXXXXX`. Its `calc/` directory was a git repo containing:
  - `calc.py`, whose `add` returned `a - b` (the bug to fix), plus `mean`;
  - `test_calc.py`, a unittest suite with 2 tests.
- The user settings (`provider: chatgpt`) were left untouched, so every OpenRouter launch passed `--provider openrouter`.
- The real `~/.hach/sessions` store was used. Its directory list was recorded before and after the pass. The two workspace-key directories created by the pass were removed in teardown, and the directory list then matched the starting list.

## Journeys

| # | Goal and oracle | Ordinary path | Variation | State |
| --- | --- | --- | --- | --- |
| J1 | Fix a bug through the TUI. Oracle: `calc.py` is fixed and the tests pass when run independently. | Asked Hach to fix `calc.py` and approved the edit and test run. Hach returned `a + b`, and an independent `python3 -m unittest` passed 2 tests ([08](evidence/2026-12-05-iterm/text/08-done.txt), [09](evidence/2026-12-05-iterm/text/09-independent-tests.txt)). | Denied twice with `n`, pressed Esc, then gave a follow-up "I changed my mind". | Explored |
| J2 | Quit and resume. Oracle: the README says "Run `hach --continue` … to pick up where you left off". | Quit with Ctrl+Q, ran `--continue`, then asked the model to recall the conversation. | Resumed a denied call; resumed after `kill -HUP`; resumed after a failed startup; resumed after an Esc-cancelled first prompt. | Explored |
| J3 | Use slash commands. Oracle: `/help` and the README. | `/status`, `/context`, `/cost`, `/diff`, `/model`, `/permissions`, `/help`. | `/doctor`, unknown `/nonsense`, Tab completion `/co` → `/code-review`, `/clear`. | Explored |

## Confirmed bugs

| Issue | User impact | Replay (short form) | Repeats | Evidence |
| --- | --- | --- | --- | --- |
| [#434](https://github.com/jonbaldie/hach/issues/434) | After the user denies a call, the model is told "Permission denied by policy". It then retries the same edit through `Edit`, and then through a `run_command` Python heredoc. | Deny an edit with `n`. | 3 denials in 2 sessions | [03](evidence/2026-12-05-iterm/text/03-after-deny.txt), [04](evidence/2026-12-05-iterm/text/04-after-second-deny.txt), [12](evidence/2026-12-05-iterm/text/12-recall.txt) |
| [#435](https://github.com/jonbaldie/hach/issues/435) | Border glyphs from the approval dialog (`┃`, `┓`) stay in the last column of transcript rows that start with `⏺`. | Press Esc in the approval dialog while `⏺` cards are behind it. | Seen in tmux and in plain iTerm2 | [05](evidence/2026-12-05-iterm/text/05-after-esc.txt), [41](evidence/2026-12-05-iterm/text/41-plain-after-esc.txt), [30-cost](evidence/2026-12-05-iterm/text/30-cost.txt) |
| [#436](https://github.com/jonbaldie/hach/issues/436) | A failed startup writes an empty `chatgpt` session with 0 turns. `--continue` then picks that session and refuses to run: "This session uses the ChatGPT plan…". | Run `hach --model openai/gpt-5.6-luna`, which fails, then `hach --provider openrouter … --continue`. | Seen in the TUI and in `-p`; 2 empty sessions created | [50](evidence/2026-12-05-iterm/text/50-continue-after-failed-start.txt), [51](evidence/2026-12-05-iterm/text/51-print-continue.txt) |
| [#437](https://github.com/jonbaldie/hach/issues/437) | TUI turns are saved only on Ctrl+Q. After a HUP (for example, closing the terminal), the completed MANGO turn was missing. | Complete a turn, run `kill -HUP <pid>`, then `--continue`. | Store unchanged before and after the HUP; confirmed in the source | [17](evidence/2026-12-05-iterm/text/17-before-hup.txt)–[21](evidence/2026-12-05-iterm/text/21-continue-after-hup.txt) |
| [#438](https://github.com/jonbaldie/hach/issues/438) | After a resume, a denied call is shown as `✓ success (27 chars)`; 27 characters is the length of the denial text. | Deny a write, quit, then `--continue`. | 2 denials | [15](evidence/2026-12-05-iterm/text/15-deny-live.txt), [16](evidence/2026-12-05-iterm/text/16-deny-resumed.txt), [11](evidence/2026-12-05-iterm/text/11-continue.txt) |
| [#439](https://github.com/jonbaldie/hach/issues/439) | A prompt cancelled with Esc stays visible in the transcript, but it is not in the model's history or in the saved session. Asked to quote the first message, the model quoted the second. | Submit a prompt, press Esc at the approval, then ask "Quote my first message…". | Seen live and after resume | [13](evidence/2026-12-05-iterm/text/13-replay-ask.txt), [14](evidence/2026-12-05-iterm/text/14-replay-recall.txt), [12](evidence/2026-12-05-iterm/text/12-recall.txt) |

Each issue gives full replay steps, the expected and actual results, and source pointers.

## Other candidates

- **Rejected: the `ctx` counter stuck at 1.6k.** The turns between the readings added only short tool outputs, which are below the display's 0.1k rounding.
- **Unresolved at the end of the pass, later confirmed as [#440](https://github.com/jonbaldie/hach/issues/440): `/clear` followed by Ctrl+Q emptied a resumed session.**
  - Observed: `sess-661e8cf2b4547` was 1014 bytes and held 2 turns before the session was resumed. After a resume, the slash-command journey, `/clear` and Ctrl+Q, it was 1 byte with `turns: 0`.
  - The pass ended without replaying it. The replay later run during the bug-fix campaign is described under [Follow-up](#follow-up-bug-fix-campaign).

## Usability observations

These are observations only; none is a confirmed bug.

- The approval dialog for `replace_file_content` shows only the tool name and file name. It does not preview the diff, so the user approves or denies blind.
- "Model not available for this ChatGPT plan" does not say that the provider came from user settings, and it does not suggest `--provider`.
- The card text is truncated mid-word: `✖ denied (Permission denied by poli)`.
- `/doctor` reports "not implemented".
- Unknown `/nonsense` is sent to the model as a billed turn, and the model invents an "Unknown command" reply. This is by design: unrecognised `/name` input goes to the model so that skills can handle it.
- After a resume, the turn counter dropped from 3 to 1 after one request, and `/cost` showed 0 tokens with "API Cost: not reported by the endpoint", even though the session metadata records a cost.
- A resumed transcript shows the system prompt as a `⚙` card.

## Cleanup and limitations

`teardown.sh` killed the tmux server, closed both iTerm2 windows it created, removed the session directories created by the pass, and removed the workspace.

The first version of the script closed iTerm2 windows inside a `repeat with w in windows` loop, and it did not close the second window. That window was closed by hand. The script now uses `close (first window whose id is N)`, and a rerun completed cleanly.

Checks after teardown:

- tmux reports `no server running on …/hach-et-iterm`;
- no `hach` or asciinema process from this pass remains; the only `hach` processes running belong to the user's own sessions;
- the only iTerm2 window left is the user's own;
- the session store's directory list matches the starting list.

Limitations:

- The video is a re-render of the PTY stream, as described under "How it was recorded".
- `drive.py` captures were taken from the tmux pane. The plain iTerm2 captures (`40-*`, `41-*`) were taken from iTerm2's own session contents.
- The full session JSONL files are not published, because they contain the system prompt and absolute paths. Only the fields quoted in the issues are included.

## Follow-up: bug-fix campaign

All eight confirmed bugs ([#434](https://github.com/jonbaldie/hach/issues/434)–[#441](https://github.com/jonbaldie/hach/issues/441)) were fixed on one integration branch, `fix/iterm-et-2026-12-05`. Issues #434, #438, #439, and #441 were fixed by Hach 0.1.30 running in `--slimline` mode with OpenRouter `google/gemini-4-neon` under `/diagnosing-bugs`, driven with the same tmux + iTerm2 method (`drive.py` typing each brief and waiting for `● idle` or `✔ ready`); #440 was drafted by that operator and verified directly, and #436, #437, #435, plus a `ToolOutcomeMsg` consolidation refactor were completed directly. Each fix commit records the confirmed hypothesis (#441's hypotheses were written up retrospectively).

Two further bugs were confirmed by replay during the campaign:

| Issue | Replay (short form) | Expected | Actual |
| --- | --- | --- | --- |
| [#440](https://github.com/jonbaldie/hach/issues/440) | Run a `-p` turn, run `--continue`, run `/clear`, then press Ctrl+Q. | The earlier session can still be resumed. | The session JSONL went from 419 bytes to 1 byte, and its metadata shows `turns: 0`. |
| [#441](https://github.com/jonbaldie/hach/issues/441) | Run `read_file` on a missing file, press Ctrl+Q, then run `--continue`. | The card still shows `✖ failed`, as it did live. | The card shows `✓ success (39 chars)`; 39 characters is the length of the error text. |

The #441 candidate came from the operator's "Further bugs" report while it was fixing #438.
