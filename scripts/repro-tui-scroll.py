#!/usr/bin/env python3
"""Check transcript scrolling through Hach's public TUI."""
from __future__ import annotations

import argparse
import json
import os
import subprocess
import tempfile
import threading
import time
from contextlib import contextmanager, nullcontext
from dataclasses import dataclass
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path


WAIT = 8
THINKING = "Thinking..."
READY = "✔ ready"
PROMPT = "Prompt (Active)"
TRANSCRIPT = "Transcript (Active)"
STATUS = "Status: idle"
TOOL = "Bash"
KEYBOARD_GUIDE = "Agent Keyboard Guide"


class CheckError(Exception):
    pass


class Gate:
    def __init__(self):
        self.arrived = threading.Event()
        self.released = threading.Event()

    def hold(self):
        self.arrived.set()
        return self.released.wait(3 * WAIT)


@dataclass
class Turn:
    answer: str
    before_tool: str = ""
    fetch_gate: Gate | None = None
    answer_gate: Gate | None = None
    before_tool_gate: Gate | None = None


class Fixture(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def reply(self, body, content_type="application/json"):
        self.send_response(200)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        if self.path == "/v1/models":
            self.reply(b'{"data":[]}')
        elif self.path in self.server.fetches:
            gate = self.server.fetches[self.path]
            if gate is not None and not gate.hold():
                self.send_error(504, "Tool fixture gate timed out")
                return
            self.reply(b"fixture tool result", "text/plain")
        else:
            self.send_error(404)

    def do_POST(self):
        if self.path != "/v1/chat/completions":
            self.send_error(404)
            return
        request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        messages = request["messages"]
        user_index = max(i for i, msg in enumerate(messages) if msg["role"] == "user")
        prompt = messages[user_index]["content"]
        turn = self.server.turns.get(prompt)
        if turn is None:
            self.send_error(400, f"Unexpected fixture prompt: {prompt!r}")
            return

        message = {"role": "assistant", "content": turn.answer}
        finish = "stop"
        if turn.before_tool and not any(msg["role"] == "tool" for msg in messages[user_index + 1:]):
            if turn.before_tool_gate is not None and not turn.before_tool_gate.hold():
                self.send_error(504, "Initial fixture gate timed out")
                return
            fetch_path = f"/tool/{len(self.server.fetches)}"
            self.server.fetches[fetch_path] = turn.fetch_gate
            message.update(content=turn.before_tool, tool_calls=[{
                "id": "fetch" + fetch_path.rsplit("/", 1)[-1],
                "type": "function",
                "function": {
                    "name": TOOL,
                    "arguments": json.dumps({
                        "command": f"curl --silent --show-error {self.server.url + fetch_path}",
                    }),
                },
            }])
            finish = "tool_calls"
        elif turn.answer_gate is not None and not turn.answer_gate.hold():
            self.send_error(504, "Completion fixture gate timed out")
            return

        self.reply(json.dumps({
            "id": "fixture",
            "choices": [{"index": 0, "message": message, "finish_reason": finish}],
        }).encode())


@contextmanager
def fixture():
    with ThreadingHTTPServer(("127.0.0.1", 0), Fixture) as server:
        server.url = f"http://127.0.0.1:{server.server_port}"
        server.turns = {}
        server.fetches = {}
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            yield server
        finally:
            for turn in server.turns.values():
                for gate in (turn.before_tool_gate, turn.fetch_gate, turn.answer_gate):
                    if gate is not None:
                        gate.released.set()
            server.shutdown()
            thread.join()


class Pane:
    def __init__(self, text):
        self.text = text
        lines = text.splitlines()
        transcript = next((i for i, line in enumerate(lines) if "💬 Transcript" in line), None)
        prompt = next((i for i, line in enumerate(lines) if "❯ Prompt" in line), None)
        self.transcript = lines[transcript + 1:prompt] if transcript is not None and prompt is not None else []
        self.prompt = lines[prompt + 1:-1] if prompt is not None else []
        self.prompt_row = prompt

    def shows(self, *markers):
        transcript = "\n".join(self.transcript)
        return all(marker in transcript for marker in markers)

    def history_rows(self):
        return [line for line in self.transcript if "↓ Latest" not in line]

    def bottom(self, marker):
        return any(marker in line for line in self.transcript[-3:])

    def row(self, marker):
        return next((i for i, line in enumerate(self.transcript) if marker in line), None)

    def excerpt(self):
        return "\n".join(self.transcript) if self.transcript else self.text


class Terminal:
    def __init__(self, binary, home, url, name, permission_mode="dontAsk"):
        self.command = ["tmux", "-L", f"hach-scroll-{os.getpid()}-{name}", "-f", "/dev/null", "-u"]
        self.workspace = home / "workspace"
        self.workspace.mkdir(exist_ok=True)
        self.argv = [
            binary, "--extended", "--provider", "openrouter", "--base-url", url + "/v1",
            "--model", "fixture", "--permission-mode", permission_mode,
        ]
        self.env = {
            key: os.environ[key] for key in ("PATH", "LANG", "LC_ALL", "LC_CTYPE", "TMPDIR")
            if key in os.environ
        }
        self.env.update(
            GHCRTS="-N2", OPENROUTER_API_KEY="fixture", HOME=str(home),
            XDG_CACHE_HOME=str(home / "cache"), CLAUDE_CONFIG_DIR=str(home / "config"),
            TERM="xterm-256color",
        )
        self.last = Pane("")

    def tmux(self, *args, check=True):
        return subprocess.run(
            [*self.command, *args], cwd=self.workspace, env=self.env,
            capture_output=True, text=True, encoding="utf-8", timeout=WAIT, check=check,
        ).stdout

    @contextmanager
    def open(self, *args):
        self.last = Pane("")
        try:
            self.tmux(
                "start-server", ";",
                "set-option", "-g", "default-terminal", "xterm-256color", ";",
                "set-option", "-g", "remain-on-exit", "on", ";",
                "new-session", "-d", "-x", "90", "-y", "24",
                *self.argv, *args,
            )
            self.wait(lambda pane: PROMPT in pane.text, "the TUI prompt")
            yield self
        finally:
            self.tmux("kill-server", check=False)

    def capture(self):
        self.last = Pane(self.tmux("capture-pane", "-p"))
        return self.last

    def wait(self, predicate, description):
        deadline = time.monotonic() + WAIT
        while True:
            pane = self.capture()
            if predicate(pane):
                return pane
            if time.monotonic() >= deadline:
                raise CheckError(f"timed out waiting for {description}")
            time.sleep(0.025)

    def at_gate(self, gate, predicate, description):
        if not gate.arrived.wait(WAIT):
            self.capture()
            raise CheckError(f"fixture never reached {description}")
        return self.wait(predicate, description)

    def key(self, *keys):
        self.tmux("send-keys", *keys)

    def type(self, text):
        self.tmux("send-keys", "-l", "--", text)

    def submit(self, text):
        self.type(text)
        self.key("Enter")

    def wheel(self, up, count=1, *, row=10):
        button = 64 if up else 65
        event = f"\x1b[<{button};40;{row}M".encode()
        self.tmux("send-keys", "-H", *(f"{byte:02x}" for byte in event * count))

    def after_keys(self):
        self.key("F1")
        self.wait(lambda pane: KEYBOARD_GUIDE in pane.text, "the keyboard guide to open")
        self.key("F1")
        return self.wait(lambda pane: KEYBOARD_GUIDE not in pane.text, "the keyboard guide to close")

    def quit(self):
        self.key("C-q")
        self.wait(lambda pane: self.tmux("display-message", "-p", "#{pane_dead}").strip() == "1",
                  "Hach to exit and save the session")


def lines(label, count=32):
    return "\n".join(f"{label} {n:02d}" for n in range(1, count + 1))


class Suite:
    def __init__(self, binary, server, root):
        self.binary = binary
        self.server = server
        self.root = root
        self.failed = False

    def check(self, name, passed, pane):
        print(f"{'PASS' if passed else 'FAIL'} {name}", flush=True)
        if not passed:
            self.failed = True
            print(pane.excerpt() or "(transcript pane unavailable)", flush=True)

    def run(self, name, story):
        home = self.root / name
        home.mkdir(mode=0o700)
        url = self.server.url if self.server is not None else "http://127.0.0.1:1"
        terminal = Terminal(self.binary, home, url, name)
        try:
            story(terminal)
        except (CheckError, OSError, subprocess.SubprocessError) as error:
            detail = getattr(error, "stderr", None) or str(error)
            self.check(f"{name} — {detail.strip()}", False, terminal.last)

    def submit(self, terminal, prompt, turn):
        self.server.turns[prompt] = turn
        terminal.submit(prompt)

    def finished(self, terminal):
        return terminal.wait(lambda pane: READY in pane.text and PROMPT in pane.text, "a completed turn")

    def seed(self, terminal, label, tool=False):
        marker = f"{label} 32"
        fetch = Gate() if tool else None
        self.submit(terminal, f"Start {label}", Turn(
            lines(label), before_tool="Fetching a fixture." if tool else "", fetch_gate=fetch,
        ))
        if fetch is not None:
            terminal.at_gate(fetch, lambda pane: "running Bash" in pane.text, "the earlier tool to run")
            fetch.released.set()
        terminal.wait(lambda pane: READY in pane.text and pane.bottom(marker), f"{marker} at the bottom")
        return marker

    def wheel_to(self, terminal, marker):
        terminal.wheel(up=False, count=50)
        pane = terminal.after_keys()
        if not pane.bottom(marker):
            raise CheckError(f"{marker} never reached the bottom after wheel-down")
        return pane

    def new_prompt(self, terminal):
        with terminal.open():
            self.seed(terminal, "EARLIER ANSWER", tool=True)
            gate = Gate()
            prompt = "NEW PROMPT AFTER TOOL"
            self.submit(terminal, prompt, Turn("SECOND ANSWER", answer_gate=gate))
            pane = terminal.at_gate(gate, lambda p: p.shows(THINKING), "the new prompt's inference request")
            self.check("new prompt keeps focus in the editor", PROMPT in pane.text, pane)
            self.check("new prompt after a tool turn stays at the bottom",
                       pane.shows(prompt) and pane.bottom(THINKING) and not pane.shows(TOOL), pane)
            gate.released.set()
            self.finished(terminal)

    def active(self, terminal):
        with terminal.open():
            fetch, answer = Gate(), Gate()
            self.submit(terminal, "Start active output", Turn(
                lines("ACTIVE ANSWER"), before_tool=lines("ACTIVE TEXT"), fetch_gate=fetch, answer_gate=answer,
            ))
            pane = terminal.at_gate(fetch, lambda p: "running Bash" in p.text, "the running tool")
            self.check("active transcript follows assistant text and the running tool",
                       pane.shows("ACTIVE TEXT 32", TOOL) and pane.bottom("running..."), pane)
            fetch.released.set()
            pane = terminal.at_gate(answer, lambda p: "● thinking..." in p.text, "inference after the tool result")
            self.check("active transcript follows the tool result and Thinking...",
                       pane.shows("ACTIVE TEXT 32", "success") and pane.bottom(THINKING), pane)
            answer.released.set()
            self.finished(terminal)

    def status_after_wheel(self, terminal, marker, from_above):
        bottom = self.wheel_to(terminal, marker)
        if from_above:
            terminal.wheel(up=True, count=5)
            terminal.wait(lambda p: not p.shows(marker), "the wheel to move above the latest answer")
        terminal.wheel(up=False, count=5 if from_above else 1)
        terminal.type("/status")
        pane = terminal.wait(lambda p: any("/status" in row for row in p.prompt), "/status in the prompt")
        returned = pane.transcript == bottom.transcript
        terminal.key("Enter")
        pane = terminal.wait(lambda p: "Type a task prompt" in p.text, "/status to be submitted")
        where = "back at" if from_above else "already at"
        self.check(f"/status stays visible after wheel-down {where} the bottom", returned and pane.bottom(STATUS), pane)

    def manual(self, terminal):
        with terminal.open("--mouse"):
            self.seed(terminal, "MANUAL SEED")
            initial, fetch, answer = Gate(), Gate(), Gate()
            prompt = "Observe output while scrolled up"
            self.submit(terminal, prompt, Turn(
                lines("MANUAL ANSWER"), before_tool=lines("MANUAL TEXT"),
                fetch_gate=fetch, answer_gate=answer, before_tool_gate=initial,
            ))
            terminal.at_gate(initial, lambda p: "● thinking..." in p.text, "the manual-scroll turn to start")
            self.wheel_to(terminal, THINKING)
            terminal.wheel(up=True, count=6)
            anchor = terminal.after_keys()
            if anchor.shows(THINKING):
                raise CheckError("wheel-up did not move away from Thinking...")
            initial.released.set()
            pane = terminal.at_gate(fetch, lambda p: "running Bash" in p.text, "new text and tool output")
            self.check("wheel-up holds position while assistant text and a tool card arrive",
                       pane.transcript == anchor.transcript, pane)
            fetch.released.set()
            pane = terminal.at_gate(answer, lambda p: "● thinking..." in p.text, "new tool result and thinking state")
            self.check("wheel-up holds position through the tool result and next thinking step",
                       pane.transcript == anchor.transcript, pane)
            self.wheel_to(terminal, THINKING)
            answer.released.set()
            pane = self.finished(terminal)
            self.check("completed turn stays visible after wheel-down back to the bottom",
                       pane.bottom("MANUAL ANSWER 32"), pane)
            self.status_after_wheel(terminal, "MANUAL ANSWER 32", from_above=True)

    def latest(self, terminal):
        with terminal.open("--mouse"):
            self.seed(terminal, "FIRST TOOL", tool=True)
            marker = self.seed(terminal, "TOOL SESSION", tool=True)
            terminal.key("Tab", "Down")
            pane = terminal.after_keys()
            self.check("Down at the last tool does not pin an old card", pane.bottom(marker), pane)
            self.check("--mouse enables TUI mouse input",
                       terminal.tmux("display-message", "-p", "#{mouse_any_flag}").strip() == "1", pane)
            terminal.key("Up", "End", "Down")
            self.check("End then Down stays live with an older selected tool", terminal.after_keys().bottom(marker), terminal.last)
            terminal.wheel(up=True, count=5)
            pane = terminal.wait(lambda p: "↓ Latest" in p.text, "the return-to-latest button")
            row = next(i for i, line in enumerate(pane.text.splitlines()) if "↓ Latest" in line)
            self.check("button sits directly above Prompt", row + 1 == pane.prompt_row, pane)
            col = pane.text.splitlines()[row].index("↓ Latest")
            event = f"\x1b[<0;{col + 1};{row + 1}M\x1b[<0;{col + 1};{row + 1}m".encode()
            terminal.tmux("send-keys", "-H", *(f"{byte:02x}" for byte in event))
            pane = terminal.wait(lambda p: p.bottom(marker) and "↓ Latest" not in p.text, "click to return to newest output")
            terminal.key("Tab")
            terminal.submit("/status")
            pane = terminal.wait(lambda p: p.bottom(STATUS), "new output after clicking Latest")
            self.check("click resumes following future output", "↓ Latest" not in pane.text, pane)

        self.default_mouse(terminal)

    def default_mouse(self, terminal):
        with terminal.open():
            marker = self.seed(terminal, "DEFAULT MOUSE")
            draft = "draft before wheel"
            terminal.type(draft)
            before = terminal.wait(lambda p: any(draft in row for row in p.prompt), "the mouse-test draft")
            self.check("default launch enables TUI mouse input",
                       terminal.tmux("display-message", "-p", "#{mouse_any_flag}").strip() == "1", before)

            terminal.key("Tab")
            terminal.wait(lambda p: TRANSCRIPT in p.text, "Transcript to gain focus for the mouse test")
            terminal.key("Tab")
            bottom = terminal.wait(lambda p: PROMPT in p.text, "Tab to return focus to Prompt")
            self.check("Tab returns to Prompt with the draft and latest output intact",
                       bottom.prompt == before.prompt and bottom.bottom(marker), bottom)

            terminal.wheel(up=True, row=bottom.prompt_row + 2)
            over_prompt = terminal.after_keys()
            self.check("wheel-up over Prompt leaves the transcript and draft in place",
                       over_prompt.transcript == bottom.transcript and over_prompt.prompt == before.prompt
                       and PROMPT in over_prompt.text, over_prompt)

            terminal.wheel(up=True, count=5)
            above = terminal.after_keys()
            self.check("wheel-up over Transcript reveals earlier output while Prompt stays active",
                       above.history_rows() != over_prompt.history_rows() and not above.shows(marker)
                       and "↓ Latest" in above.text and above.prompt == before.prompt and PROMPT in above.text, above)

            terminal.wheel(up=False, count=6)
            restored = terminal.after_keys()
            self.check("wheel-down over Transcript restores the latest output and draft",
                       restored.transcript == bottom.transcript and restored.prompt == before.prompt
                       and PROMPT in restored.text, restored)

            edited = draft + " still editable"
            terminal.type(" still editable")
            pane = terminal.wait(lambda p: any(edited in row for row in p.prompt), "typing to extend the draft")
            self.check("typing after wheel scrolling extends the draft in Prompt", PROMPT in pane.text, pane)

    def already_at_bottom(self, terminal):
        with terminal.open("--mouse"):
            self.seed(terminal, "PINNED SEED")
            gate = Gate()
            self.submit(terminal, "Finish while pinned", Turn(lines("PINNED ANSWER"), answer_gate=gate))
            terminal.at_gate(gate, lambda p: "● thinking..." in p.text, "the pinned turn to start")
            self.wheel_to(terminal, THINKING)
            terminal.wheel(up=False)
            if not terminal.after_keys().bottom(THINKING):
                raise CheckError("the transcript moved away from Thinking... before the completion")
            gate.released.set()
            pane = self.finished(terminal)
            self.check("completed turn stays visible after wheel-down already at the bottom",
                       pane.bottom("PINNED ANSWER 32"), pane)
            self.status_after_wheel(terminal, "PINNED ANSWER 32", from_above=False)

    def resume(self, terminal):
        with terminal.open():
            marker = self.seed(terminal, "SAVED ANSWER")
            terminal.quit()
        with terminal.open("--continue"):
            pane = terminal.capture()
            self.check("--continue opens on the newest saved messages",
                       pane.bottom(marker) and not pane.shows("No dialogue yet."), pane)

    def layout(self, terminal):
        with terminal.open():
            marker = self.seed(terminal, "LAYOUT ANSWER")
            terminal.type("wrap this draft " * 24 + "DRAFT-END")
            pane = terminal.wait(lambda p: any("DRAFT-END" in row for row in p.prompt), "the full draft to render")
            wrapped = sum(bool(row.strip()) for row in pane.prompt)
            self.check("typing a draft with at least four wrapped rows keeps the latest lines visible",
                       wrapped >= 4 and pane.bottom(marker), pane)

            terminal.key("C-u")
            before = terminal.wait(lambda p: "Type a task prompt" in p.text, "the draft to clear")
            if not before.bottom(marker):
                raise CheckError("the latest answer was hidden before resizing")
            terminal.tmux("resize-window", "-x", "90", "-y", "17")
            pane = terminal.wait(lambda p: p.prompt_row == before.prompt_row - 7,
                                 "the prompt to be redrawn in the 17-row terminal")
            self.check("shrinking the terminal from 24 to 17 rows keeps the latest lines visible",
                       pane.bottom(marker), pane)

    def tab(self, terminal):
        with terminal.open():
            marker = self.seed(terminal, "TAB ANSWER", tool=True)
            terminal.key("Tab")
            pane = terminal.wait(lambda p: TRANSCRIPT in p.text, "Transcript to gain focus")
            self.check("Tab from Prompt to Transcript preserves the bottom after a tool turn",
                       pane.bottom(marker) and not pane.shows(TOOL), pane)

    def narrow_help(self, terminal):
        def page_to_last_shortcut(pane):
            for _ in range(30):
                previous = pane.text
                terminal.key("PageDown")
                pane = terminal.wait(lambda p: KEYBOARD_GUIDE in p.text and p.text != previous,
                                     "PageDown to advance the guide")
                if "Quit application" in pane.text:
                    return pane
            raise CheckError("PageDown did not reach the last shortcut")

        with terminal.open():
            terminal.type("draft stays put")
            terminal.tmux("resize-window", "-x", "36", "-y", "12")
            pane = terminal.wait(lambda p: len(p.text.splitlines()) == 12 and any("draft stays put" in row for row in p.prompt),
                                 "the draft in the resized terminal")
            self.check("the narrow footer advertises F1 and Ctrl+Q",
                       "F1 help" in pane.text and "^Q quit" in pane.text, pane)
            terminal.key("F1")
            pane = terminal.wait(lambda p: KEYBOARD_GUIDE in p.text, "the narrow guide")
            self.check("the guide starts at the first section and shows how to scroll",
                       "Navigation & Global" in pane.text and "Esc close" in pane.text, pane)
            pane = page_to_last_shortcut(pane)
            self.check("PageDown reaches the last shortcut with dismissal still visible",
                       "Esc close" in pane.text, pane)
            terminal.key("Escape")
            terminal.wait(lambda p: KEYBOARD_GUIDE not in p.text and any("draft stays put" in row for row in p.prompt),
                          "Escape to return to the unchanged draft")
            terminal.key("F1")
            pane = terminal.wait(lambda p: KEYBOARD_GUIDE in p.text, "the guide to reopen")
            self.check("reopening the guide resets scroll", "Navigation & Global" in pane.text, pane)
            page_to_last_shortcut(pane)
            terminal.tmux("resize-window", "-x", "80", "-y", "12")
            terminal.wait(lambda p: KEYBOARD_GUIDE in p.text and "Navigation & Global" in p.text,
                          "the reflowed guide to reset scroll after widening")
            print("PASS widening the terminal keeps guide entries visible", flush=True)
            terminal.key("Escape")
            terminal.wait(lambda p: KEYBOARD_GUIDE not in p.text, "the guide to close before submit")
            gate = Gate()
            self.server.turns["draft stays put"] = Turn("Finished after help", answer_gate=gate)
            terminal.key("Enter")
            terminal.at_gate(gate, lambda p: THINKING in p.text, "the held inference request")
            terminal.key("F1")
            terminal.wait(lambda p: KEYBOARD_GUIDE in p.text, "help during a running turn")
            terminal.key("Escape")
            terminal.wait(lambda p: KEYBOARD_GUIDE not in p.text and THINKING in p.text,
                          "Escape to dismiss help without cancelling the turn")
            gate.released.set()
            terminal.wait(lambda p: READY in p.text and p.shows("Finished after help"), "the original turn to finish")
            print("PASS Escape dismisses help without cancelling a turn", flush=True)

    def traverse_history(self, terminal, above):
        origin = previous = above.history_rows()
        for key in ("PageUp", "PageDown"):
            for _ in range(45):
                terminal.key(key)
                pane = terminal.wait(lambda p: p.history_rows() != previous, f"{key} in long history")
                current = pane.history_rows()
                overlap = current[5:] == previous[:-5] if key == "PageUp" else current[:-5] == previous[5:]
                if not overlap or "↓ Latest" not in pane.text:
                    raise CheckError(f"{key} skipped rows in long history")
                previous = current
        self.check("paging across history windows and back preserves every row", previous == origin, pane)

    def resize(self, terminal, height):
        terminal.tmux("resize-window", "-x", "90", "-y", str(height))
        terminal.wait(lambda p: len(p.text.splitlines()) == height and p.prompt_row == height - 3
                      and "↓ Latest" in p.text, f"history at terminal height {height}")
        return terminal.after_keys()

    def clear_browsing_draft(self, terminal):
        draft = "wrapped draft " * 38 + "DRAFT-END"
        terminal.type(draft)
        terminal.key(*(["PageUp"] * 70))
        terminal.after_keys()
        terminal.key(*(["PageDown"] * 23))
        for _ in range(21):
            terminal.key("PageDown")
            before = terminal.after_keys()
            terminal.key("C-u")
            after = terminal.wait(lambda p: "Type a task prompt" in p.text, "the draft to clear")
            rows = before.history_rows()
            if len(after.history_rows()) < len(rows) + 4 or after.history_rows()[:len(rows)] != rows:
                self.check("clearing a tall draft keeps the history anchor", False, after)
                return
            terminal.type(draft)
        terminal.key("C-u")
        self.check("clearing a tall draft keeps the history anchor across paging boundaries", True, after)

    def history_edges(self, terminal):
        sessions = terminal.workspace / ".agents/sessions"
        sessions.mkdir(parents=True)
        (sessions / "edges.meta.json").write_text(json.dumps({
            "id": "edges", "created_at": "2026-12-04T00:00:00Z",
            "model": "fixture", "turns": 56, "provider": "openrouter",
        }))
        with (sessions / "edges.jsonl").open("w") as output:
            for n in range(1, 56):
                print(json.dumps({"role": "user", "content": f"PROMPT {n:02d}"}), file=output)
                print(json.dumps({"role": "assistant", "content": f"ANSWER {n:02d}"}), file=output)
            for message in (
                {"role": "user", "content": "Fetch the fixture"},
                {"role": "assistant", "content": None, "tool_calls": [{
                    "id": "fetch", "type": "function", "function": {"name": TOOL, "arguments": "{}"},
                }]},
                {"role": "tool", "tool_call_id": "fetch", "name": TOOL, "content": "fixture result"},
                {"role": "assistant", "content": lines("TAIL")},
            ):
                print(json.dumps(message), file=output)

        with terminal.open("--session-id", "edges", "--mouse"):
            bottom = terminal.wait(lambda p: p.bottom("TAIL 32"), "the saved live tail")
            terminal.type("x" * 450 + "DRAFT-END")
            terminal.wait(lambda p: "DRAFT-END" in p.text and p.prompt_row == bottom.prompt_row - 5,
                          "a six-row draft")
            terminal.wheel(up=True)
            before = terminal.wait(lambda p: "↓ Latest" in p.text, "one wheel notch above the tail")
            terminal.key("C-u")
            after = terminal.wait(lambda p: "Type a task prompt" in p.text, "the cleared draft")
            rows = before.history_rows()
            self.check("clearing six draft rows preserves the near-tail anchor "
                       f"({rows[0].strip()} → {after.history_rows()[0].strip()})",
                       after.prompt_row == bottom.prompt_row and after.history_rows()[:len(rows)] == rows
                       and "↓ Latest" in after.text, after)

            terminal.key("Tab", "End", "Up")
            terminal.wait(lambda p: p.shows(TOOL, "↵ details"), "the selected collapsed tool")
            for key, detail in (("Enter", "(expanded)"), ("Space", "↵ details")):
                terminal.key(*(["Up"] * 600))
                first = terminal.after_keys()
                if not first.shows("PROMPT 01") or first.shows(TOOL):
                    raise CheckError(f"{key} probe did not reach the first prompt with the tool offscreen")
                terminal.key(key)
                toggled = terminal.after_keys()
                self.check(f"{key} reveals the offscreen selected tool with {detail}",
                           toggled.shows(TOOL, detail), toggled)

    def boundary(self, terminal):
        with terminal.open("--mouse"):
            for n in range(1, 56):
                marker = f"BOUNDARY ANSWER {n:02d}"
                self.submit(terminal, f"BOUNDARY PROMPT {n:02d}", Turn(marker))
                terminal.wait(lambda p: READY in p.text and p.shows(marker), marker)
            bottom = terminal.wait(lambda p: p.bottom("BOUNDARY ANSWER 55"), "BOUNDARY ANSWER 55 at the bottom")
            terminal.wheel(up=True)
            above = terminal.after_keys()
            near_tail = "BOUNDARY ANSWER 54"
            bottom_row, above_row = bottom.row(near_tail), above.row(near_tail)
            self.check("wheel-up with 110 items moves up locally from the bottom",
                       bottom_row is not None and above_row is not None and 1 <= above_row - bottom_row <= 5, above)
            short = self.resize(terminal, 17)
            rows = short.history_rows()
            self.check("shrinking history preserves its top rows", rows == above.history_rows()[:len(rows)], short)
            restored = self.resize(terminal, 24)
            self.check("restoring terminal height preserves the original history", restored.transcript == above.transcript, restored)
            terminal.key("Tab", "End", "Tab")
            terminal.wheel(up=True)
            self.traverse_history(terminal, terminal.after_keys())
            terminal.wheel(up=False)
            terminal.type("/status")
            pane = terminal.wait(lambda p: any("/status" in row for row in p.prompt), "the boundary /status prompt")
            self.check("wheel-down with 110 items returns to the same bottom",
                       pane.transcript == bottom.transcript, pane)
            terminal.key("Enter")
            pane = terminal.wait(lambda p: "Type a task prompt" in p.text, "the boundary /status submission")
            self.check("wheel-down with 110 items re-enables auto-scroll",
                       pane.bottom(STATUS), pane)
            self.clear_browsing_draft(terminal)
            terminal.key(*(["PageUp"] * 100 + ["PageDown"] * 10))
            before = terminal.after_keys()
            tall = self.resize(terminal, 350)
            rows = before.history_rows()
            self.check("enlarging history fills the new rows from the same anchor",
                       tall.history_rows()[:len(rows)] == rows, tall)
            self.resize(terminal, 24)
            terminal.key("Tab", "End", "Tab")
            self.seed(terminal, "AFTER TOOL", tool=True)
            terminal.key("Tab", "Up")
            selected = terminal.wait(lambda p: p.shows(TOOL) and "↓ Latest" in p.text, "selected tool")
            selected = self.resize(terminal, 17)
            self.check("the selected tool stays visible after shrinking", selected.shows(TOOL), selected)
            terminal.wheel(up=True)
            above = terminal.after_keys()
            self.check("wheel above a selected tool keeps its place in long history",
                       selected.shows(TOOL) and above.row(TOOL) == selected.row(TOOL) + 2, above)
            terminal.key(*(["PageUp"] * 55))
            earlier = terminal.after_keys()
            self.check("paging back leaves the tool off screen", not earlier.shows(TOOL), earlier)
            terminal.key("Up")
            selected = terminal.after_keys()
            self.check("selecting an offscreen tool brings its card back into view",
                       selected.shows(TOOL) and "↓ Latest" in selected.text, selected)
            terminal.key(*(["Up"] * 600))
            first = terminal.after_keys()
            self.check("repeated Up at the first tool reaches the beginning of history",
                       first.shows("BOUNDARY PROMPT 01") and "↓ Latest" in first.text, first)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("hach", type=Path, metavar="PATH_TO_HACH")
    selection = parser.add_mutually_exclusive_group()
    selection.add_argument("--narrow-help", dest="story", action="store_const", const="narrow-help",
                         help="run just the narrow keyboard guide story")
    selection.add_argument("--history-edges", dest="story", action="store_const", const="history-edges",
                         help="run just the offline scroll-anchor and tool-toggle probes")
    args = parser.parse_args()
    binary = args.hach.resolve()
    if not binary.is_file() or not os.access(binary, os.X_OK):
        parser.error(f"not an executable: {binary}")

    try:
        endpoint = nullcontext() if args.story == "history-edges" else fixture()
        with tempfile.TemporaryDirectory(prefix="hach-scroll-") as tmp, endpoint as server:
            suite = Suite(str(binary), server, Path(tmp))
            stories = (
                ("latest", suite.latest), ("new-prompt", suite.new_prompt), ("active", suite.active),
                ("manual", suite.manual), ("pinned", suite.already_at_bottom),
                ("continue", suite.resume), ("layout", suite.layout),
                ("tab", suite.tab), ("boundary", suite.boundary),
                ("narrow-help", suite.narrow_help), ("history-edges", suite.history_edges),
            )
            for name, story in stories:
                if args.story is None or args.story == name:
                    suite.run(name, story)
            return int(suite.failed)
    except OSError as error:
        print(f"FAIL fixture setup — {error}\n(transcript pane unavailable)")
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
