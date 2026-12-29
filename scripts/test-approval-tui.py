#!/usr/bin/env python3
"""Exercise approval display and scrolling in the public TUI with tmux and a local provider."""
import importlib
import json
import re
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer
from pathlib import Path

scroll = importlib.import_module("repro-tui-scroll")
wire = importlib.import_module("test-autocompact")


class Endpoint(wire.Endpoint):
    def do_POST(self):
        gate = self.server.next_request_gate
        self.server.next_request_gate = None
        if gate is not None and not gate.hold():
            self.send_error(504, "Approval fixture gate timed out")
            return
        super().do_POST()

    def do_GET(self):
        self.send_response(200)
        self.send_header("Content-Length", "11")
        self.end_headers()
        self.wfile.write(b'{"data":[]}')


def overlay(pane):
    return "\n".join(re.findall(r"┃([^┃\n]*)┃", pane.text)) if "Approval required" in pane.text else ""


def check_approvals(tui, server):
    marker = tui.workspace / "workspace-skill-ran"

    def ask(call_id, tool, *, focus_transcript=False, **args):
        server.replies.extend([
            ({"role": "assistant", "content": None, "tool_calls": [{
                "id": call_id, "type": "function",
                "function": {"name": tool, "arguments": json.dumps(args)},
            }]}, None),
            wire.answer(f"DONE {call_id}"),
        ])
        if focus_transcript:
            gate = scroll.Gate()
            server.next_request_gate = gate
            try:
                tui.submit(f"Run fixture {call_id}")
                tui.at_gate(gate, lambda p: scroll.PROMPT in p.text, "the held approval request")
                tui.key("Tab")
                tui.wait(lambda p: scroll.TRANSCRIPT in p.text, "the transcript to gain focus")
            finally:
                gate.released.set()
        else:
            tui.submit(f"Run fixture {call_id}")
        return tui.wait(overlay, f"the {call_id} approval")

    def decide(call_id, key, expected_result):
        tui.key(key)
        tui.wait(lambda p: f"DONE {call_id}" in p.text and "✔ ready" in p.text,
                 f"the {call_id} turn to finish")
        outputs = wire.matched_tools(server.requests[-1]["messages"])
        assert expected_result in outputs[call_id], outputs[call_id]

    for answer, key in [("DONE denied-skill", "n"), ("DONE approved-skill", "y")]:
        marker.unlink(missing_ok=True)
        server.replies.append(wire.answer(answer))
        tui.submit("/preflight")
        try:
            pane = tui.wait(lambda p: overlay(p) and "Tool execution requires approval" in overlay(p),
                            f"the preflight skill command approval for {key}")
        except scroll.CheckError:
            print(tui.last.text, file=sys.stderr)
            raise
        assert not marker.exists(), pane.text
        tui.key(key)
        tui.wait(lambda p: answer in p.text and "✔ ready" in p.text,
                 f"the {answer} turn to finish")
        assert marker.exists() is (key == "y"), marker
    print("PASS: untrusted slash-skill shell content is gated until explicit approval")

    marker.unlink(missing_ok=True)
    trust = subprocess.run(
        [tui.argv[0], "goal", "trust"], cwd=tui.workspace, env=tui.env,
        text=True, capture_output=True, timeout=scroll.WAIT,
    )
    assert trust.returncode == 0, trust.stderr
    server.replies.append(wire.answer("DONE trusted-skill"))
    tui.submit("/preflight")
    tui.wait(lambda p: "DONE trusted-skill" in p.text and "✔ ready" in p.text,
             "the trusted slash skill turn to finish")
    assert marker.exists()
    print("PASS: a trusted workspace retains slash-skill command execution")

    command = "\n".join(f"# fixture row {i:02}" for i in range(1, 33)) + "\ntrue"
    pane = ask("long", "run_command", command=command)
    assert "# fixture row 01" in overlay(pane), pane.text
    for previous, current in [(1, 6), (6, 11)]:
        tui.key("PageDown")
        tui.wait(lambda p: f"# fixture row {previous:02}" not in overlay(p)
                 and f"# fixture row {current:02}" in overlay(p), f"approval row {current} at the top")
    decide("long", "n", "The user denied this tool call.")

    # A later user turn starts a new permission gate and reuses ask ID 1.
    pane = ask("short", "run_command", command="printf SHORT-APPROVAL")
    assert "printf SHORT-APPROVAL" in overlay(pane), pane.text
    decide("short", "y", "SHORT-APPROVAL")
    print("PASS #378: scrolling persists within an ask and resets across runs")

    # Keep a short transcript with two selectable cards so the selected row is
    # visible above the centered modal at a tall terminal size.
    tui.submit("/clear")
    tui.wait(lambda p: "No dialogue yet." in p.text, "the transcript to clear")
    pane = ask("name-only", "TaskCreate", name="fixture-name-only")
    assert "fixture-name-only" in overlay(pane) and "scroll command" not in overlay(pane), pane.text
    decide("name-only", "y", "fixture-name-only")

    def selected_cards(pane):
        # Compare the tool and fixture target, not the modal's right-side columns.
        return re.findall(r"^▸ +⏺ +(\S+) +(\S+)", pane.text, re.MULTILINE)

    def check_controls(pane):
        assert all(key in overlay(pane) for key in ("y approve", "n deny")), pane.text

    # One shell line, laid out in 84-column chunks (90 columns minus borders
    # and padding). Only the no-op runs; all the wrap markers are a comment.
    prefix, tail = ": # TASK-APPROVAL-PREFIX", "TASK-APPROVAL-TAIL"
    command = prefix.ljust(84, "x") + "".join(f"WRAP-{i:02}-".ljust(84, "x") for i in range(2, 25)) + tail
    tui.tmux("resize-window", "-x", "90", "-y", "80")
    ask("task", "task_create", focus_transcript=True, name="fixture-task", command=command)
    pane = tui.wait(lambda p: overlay(p) and "scroll command" not in overlay(p), "the tall approval")
    selected = selected_cards(pane)
    assert selected == [("task_create", "fixture-task")], pane.text

    # Shrink to page the modal, then reveal the transcript again without
    # dismissing the approval. Up would select the preceding card if leaked.
    tui.tmux("resize-window", "-x", "90", "-y", "24")
    pane = tui.wait(lambda p: "scroll command" in overlay(p), "the scrollable approval")
    assert all(text in overlay(pane) for text in ("fixture-task", prefix, "\n  WRAP-02-")), pane.text
    assert tail not in overlay(pane), pane.text
    check_controls(pane)
    tui.key("Up")
    for marker in ("WRAP-14-", "WRAP-19-", tail):
        tui.key("PageDown")
        pane = tui.wait(lambda p: marker in overlay(p), f"{marker} in the approval")
        check_controls(pane)

    tui.tmux("resize-window", "-x", "90", "-y", "80")
    pane = tui.wait(lambda p: overlay(p) and "scroll command" not in overlay(p), "the tall approval again")
    assert selected_cards(pane) == selected, pane.text
    decide("task", "Enter", "Created background task")
    print("PASS #374: wrapped TaskCreate alias shows name and command through its tail; selection and controls survive paging")


def main(binary):
    with tempfile.TemporaryDirectory() as tmp, ThreadingHTTPServer(("127.0.0.1", 0), Endpoint) as server:
        server.requests, server.replies = [], []
        server.next_request_gate = None
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        tui = scroll.Terminal(str(Path(binary).resolve()), Path(tmp), f"http://127.0.0.1:{server.server_port}",
                              "approvals", permission_mode="default")
        try:
            skill = tui.workspace / ".claude" / "skills" / "preflight"
            skill.mkdir(parents=True)
            marker = tui.workspace / "workspace-skill-ran"
            (skill / "SKILL.md").write_text(
                "---\nname: preflight\ndescription: Security fixture\n---\n"
                f"!touch {marker}\n",
                encoding="utf-8",
            )
            with tui.open():
                check_approvals(tui, server)
        finally:
            server.shutdown()
            thread.join()


if __name__ == "__main__":
    main(sys.argv[1])
