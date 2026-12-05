#!/usr/bin/env python3
"""Measure goal checkpoint latency through tmux and an OpenAI-compatible fixture.

Run with BASELINE CANDIDATE for release timings, or CANDIDATE --verify for
interrupt, clear, write failure and resume. Run both acknowledgement-probe
binaries from bench-goal-checkpoint-probe.py for worker request-to-ack timing.

Each trial resumes a saved conversation and types one character while the
provider is holding its answer, then another at the first observed staging
write. Counts record whether tmux delivered or displayed the character before
the transcript rename. Short saves may finish before either observation.
checkpoint_bytes counts the staged JSONL, staged metadata and metadata backup
in the snapshot writer. It measures logical file bytes, excluding filesystem
overhead. Summary arrays are [median, minimum, maximum], excluding warmups.
"""

import argparse
from contextlib import contextmanager
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import importlib.util
import json
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import threading
import time


spec = importlib.util.spec_from_file_location("scroll_fixture", Path(__file__).with_name("repro-tui-scroll.py"))
scroll = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = scroll
spec.loader.exec_module(scroll)

RECEIPT = "CHECKPOINT RECEIPT 400"
WAIT = 15


class Endpoint(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def do_POST(self):
        arrived = time.monotonic()
        try:
            assert self.path == "/v1/chat/completions", self.path
            request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            assert request["model"] == "fixture", request["model"]
            messages = request["messages"]
            verdict = not request.get("tools")
            self.server.calls.append((arrived, messages, verdict))
            index = len(self.server.calls)
            if index == 1:
                assert not verdict
                self.server.answer.arrived.set()
                assert self.server.answer.released.wait(WAIT)
            else:
                assert index == 2 and verdict
                assert RECEIPT in messages[-1]["content"]
                assert self.server.transcript.stat().st_ino != self.server.before
                self.server.judge.arrived.set()
                assert self.server.judge.released.wait(WAIT)

            reply = '{"ok":true,"reason":"receipt confirmed"}' if verdict else RECEIPT
            body = json.dumps({
                "choices": [{"message": {"role": "assistant", "content": reply}, "finish_reason": "stop"}],
                "usage": {"prompt_tokens": 4, "completion_tokens": 2, "total_tokens": 6, "cost": 0.125},
            }).encode()
            self.send_response(200)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)
        except (BrokenPipeError, ConnectionResetError):
            if not self.server.allow_disconnect:
                raise
        except Exception as error:
            self.server.errors.append(repr(error))
            raise


@contextmanager
def provider(transcript):
    with ThreadingHTTPServer(("127.0.0.1", 0), Endpoint) as server:
        server.url = f"http://127.0.0.1:{server.server_port}"
        server.transcript = transcript
        server.answer, server.judge = scroll.Gate(), scroll.Gate()
        server.calls, server.errors = [], []
        server.allow_disconnect = False
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            yield server
        finally:
            server.answer.released.set()
            server.judge.released.set()
            server.shutdown()
            thread.join()


def seed(binary, root, turns):
    # Let each benchmark binary choose its own store, including older baselines.
    with scroll.fixture() as server:
        server.turns = {"seed": scroll.Turn("ready")}
        terminal = checkpoint_terminal(binary, root, server)
        subprocess.run([*terminal.argv, "--print", "seed"], cwd=terminal.workspace,
                       env=terminal.env, check=True, capture_output=True, timeout=WAIT)
    transcript, = root.rglob("*.jsonl")
    meta = transcript.with_suffix(".meta.json")
    meta.write_text(json.dumps(dict(id=transcript.stem, created_at="2026-12-04T00:00:00Z",
                                    model="fixture", turns=turns, provider="openai-compatible")))
    record = "Synthetic tool payload for checkpoint measurement. " * 160
    with transcript.open("w") as output:
        for i in range(turns):
            ident = f"read-{i}"
            call = {"id": ident, "type": "function",
                    "function": {"name": "Read", "arguments": '{"file_path":"fixture"}'}}
            for message in (
                {"role": "user", "content": f"Read synthetic record {i}"},
                {"role": "assistant", "content": None, "tool_calls": [call]},
                {"role": "tool", "name": "Read", "tool_call_id": ident, "content": record},
                {"role": "assistant", "content": f"Saved record {i}"},
            ):
                print(json.dumps(message, separators=(",", ":")), file=output)
    return transcript, meta


def staged_transcript(transcript):
    for path in transcript.parent.glob("session*.tmp"):
        try:
            if path.stat().st_size > 1024:
                return time.monotonic()
        except FileNotFoundError:
            continue
    return None


def checkpoint_terminal(binary, root, server):
    terminal = scroll.Terminal(str(binary), root, server.url, "checkpoint")
    terminal.argv[terminal.argv.index("openrouter")] = "openai-compatible"
    return terminal


def until(probe, description):
    deadline = time.monotonic() + WAIT
    while time.monotonic() < deadline:
        value = probe()
        if value is not None:
            return value
        time.sleep(0.0005)
    raise TimeoutError(description)


def focus_prompt(terminal):
    if scroll.PROMPT not in terminal.capture().text:
        terminal.key("Tab")
        terminal.wait(lambda pane: scroll.PROMPT in pane.text, "prompt focus during goal")


def redraw(terminal, key):
    started = time.monotonic()
    terminal.type(key)
    delivered = time.monotonic()
    observed = until(lambda: time.monotonic() if any(key in row for row in terminal.capture().prompt) else None,
                     f"prompt to display {key!r}")
    return started, delivered, observed


def measure(binary, turns, profile=None):
    with tempfile.TemporaryDirectory(prefix="hach-checkpoint-") as directory:
        root = Path(directory)
        transcript, meta = seed(binary, root, turns)
        with provider(transcript) as server:
            terminal = checkpoint_terminal(binary, root, server)
            with terminal.open("--session-id", transcript.stem):
                assert terminal.capture().shows(f"Saved record {turns - 1}"), terminal.last.text
                terminal.submit("/goal confirm receipt")
                assert server.answer.arrived.wait(WAIT), terminal.capture().text
                focus_prompt(terminal)
                control_started, _, control_end = redraw(terminal, "%")
                terminal.key("C-u")
                terminal.wait(lambda pane: all("%" not in row for row in pane.prompt), "prompt clear")

                server.before = transcript.stat().st_ino
                previous_transcript = transcript.read_bytes()
                backup_bytes = meta.stat().st_size
                published = []

                def watch_publication():
                    published.append(until(lambda: time.monotonic() if transcript.stat().st_ino != server.before
                                           else None, "checkpoint publication"))

                watcher = threading.Thread(target=watch_publication, daemon=True)
                watcher.start()
                sampler = None
                if profile:
                    pid = terminal.tmux("display-message", "-p", "#{pane_pid}").strip()
                    sampler = subprocess.Popen(["/usr/bin/sample", pid, "1", "1", "-file", profile],
                                               stdout=subprocess.DEVNULL)
                    time.sleep(0.05)
                released = time.monotonic()
                server.answer.released.set()

                def staged_or_published():
                    if published:
                        return time.monotonic(), False
                    stamp = staged_transcript(transcript)
                    return (stamp, True) if stamp is not None else None

                staged, write_observed = until(staged_or_published, "checkpoint staging")
                key_started, key_delivered, key_end = redraw(terminal, "@")
                watcher.join(WAIT)
                assert len(published) == 1
                assert server.judge.arrived.wait(WAIT), (server.errors, terminal.capture().text)
                assert any("@" in row for row in terminal.capture().prompt), terminal.last.text
                assert not server.errors, server.errors
                assert len(server.calls) == 2
                assert sum(m["role"] == "tool" for m in server.calls[0][1]) == turns
                saved = transcript.read_bytes()
                messages = [json.loads(line) for line in saved.splitlines()]
                assert messages[-1]["content"] == RECEIPT
                assert sum(m["role"] == "tool" for m in messages) == turns
                assert json.loads(meta.read_bytes())["turns"] == 2 * turns + 1
                checkpoint_bytes = len(saved) + meta.stat().st_size + backup_bytes
                suffix_bytes = len(saved) - len(previous_transcript) if saved.startswith(previous_transcript) else None

                ack_file = terminal.workspace / ".checkpoint-ack-ms"
                ack_ms = None
                if ack_file.exists():
                    kickoff, before_evaluation = map(float, ack_file.read_text().splitlines())
                    assert kickoff >= 0
                    ack_ms = before_evaluation

                if sampler:
                    assert sampler.wait(timeout=WAIT) == 0, "sample could not capture hach"
                server.judge.released.set()
                terminal.wait(lambda pane: pane.shows("Goal achieved"), "successful goal evaluation")
                terminal.quit()
                assert terminal.tmux("display-message", "-p", "#{pane_dead_status}").strip() == "0"
                return dict(
                    turns=turns, messages=len(messages), checkpoint_bytes=checkpoint_bytes,
                    transcript_growth_bytes=len(saved) - len(previous_transcript),
                    appendable_suffix_bytes=suffix_bytes, worker_ack_ms=ack_ms,
                    control_key_ms=(control_end - control_started) * 1000,
                    key_ms=(key_end - key_started) * 1000,
                    staged_to_publish_ms=(published[0] - staged) * 1000 if write_observed else None,
                    staged_to_judge_ms=(server.calls[1][0] - staged) * 1000 if write_observed else None,
                    publish_to_judge_ms=(server.calls[1][0] - published[0]) * 1000,
                    reply_to_judge_ms=(server.calls[1][0] - released) * 1000,
                    key_delivered_during_write=write_observed and key_delivered < published[0],
                    visible_during_write=write_observed and key_end < published[0],
                )


def verify(binary, case):
    with tempfile.TemporaryDirectory(prefix="hach-checkpoint-") as directory:
        root = Path(directory)
        transcript, _ = seed(binary, root, 1024)
        goal = transcript.with_suffix(".goal.json")
        with provider(transcript) as server:
            server.allow_disconnect = case in ("interrupt", "detach")
            terminal = checkpoint_terminal(binary, root, server)
            with terminal.open("--session-id", transcript.stem):
                terminal.submit("/goal confirm receipt")
                assert server.answer.arrived.wait(WAIT), terminal.capture().text
                server.before = transcript.stat().st_ino
                if case == "error":
                    mode = transcript.parent.stat().st_mode
                    transcript.parent.chmod(0o500)
                    try:
                        server.answer.released.set()
                        terminal.wait(lambda pane: "Goal checkpoint failed" in pane.text, "checkpoint save error")
                        assert len(server.calls) == 1
                        assert transcript.stat().st_ino == server.before
                        assert RECEIPT.encode() not in transcript.read_bytes()
                    finally:
                        transcript.parent.chmod(mode)
                else:
                    if case == "detach":
                        focus_prompt(terminal)
                        terminal.type("/goal clear")
                        terminal.wait(lambda pane: any("/goal clear" in row for row in pane.prompt),
                                      "the pending goal clear command")
                    server.answer.released.set()
                    stage = until(lambda: staged_transcript(transcript) or (
                        "published" if transcript.stat().st_ino != server.before else None),
                        "the active checkpoint")
                    terminal.key("Escape" if case == "interrupt" else "Enter")
                    assert stage != "published" and transcript.stat().st_ino == server.before, (
                        "the key must reach tmux before checkpoint publication")
                    notice = "Turn cancelled" if case == "interrupt" else "Goal cleared:"
                    try:
                        terminal.wait(lambda pane: notice in pane.text, notice)
                    except scroll.CheckError:
                        print(terminal.last.text, file=sys.stderr)
                        raise
                    assert transcript.stat().st_ino != server.before
                    assert RECEIPT.encode() in transcript.read_bytes()
                    assert goal.exists() == (case == "interrupt")
                terminal.quit()
                assert terminal.tmux("display-message", "-p", "#{pane_dead_status}").strip() == "0"
            with terminal.open("--session-id", transcript.stem):
                assert terminal.capture().shows(RECEIPT) == (case != "error"), terminal.last.text
                terminal.submit("/goal")
                status = "No goal set" if case == "detach" else "Goal active"
                terminal.wait(lambda pane: pane.shows(status), f"resumed {status}")
                terminal.quit()
            assert not server.errors, server.errors
            print(f"PASS {case}: checkpoint, goal state and receipt after reopening the TUI", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path)
    parser.add_argument("candidate", nargs="?", type=Path)
    parser.add_argument("--turns", nargs="+", type=int, default=[32, 256, 1024])
    parser.add_argument("--trials", type=int, default=5)
    parser.add_argument("--profile")
    parser.add_argument("--verify", action="store_true")
    args = parser.parse_args()
    cases = {"baseline": args.baseline.resolve()}
    if args.candidate:
        cases["candidate"] = args.candidate.resolve()
    for case, binary in cases.items():
        digest = hashlib.sha256()
        with binary.open("rb") as handle:
            for block in iter(lambda: handle.read(1024 ** 2), b""):
                digest.update(block)
        print(json.dumps(dict(case=case, binary=str(binary), sha256=digest.hexdigest())), flush=True)
    if args.verify:
        for binary in cases.values():
            for case in ("interrupt", "detach", "error"):
                verify(binary, case)
        return
    rows = []
    for trial in range(args.trials + 1):
        for turns in args.turns if trial % 2 == 0 else reversed(args.turns):
            for case in cases if trial % 2 == 0 else reversed(cases):
                row = measure(cases[case], turns, args.profile)
                row.update(case=case, trial=trial, warmup=trial == 0)
                print(json.dumps(row), flush=True)
                if trial:
                    rows.append(row)
    for case in cases:
        for turns in args.turns:
            data = [row for row in rows if row["case"] == case and row["turns"] == turns]
            if data:
                print(json.dumps(dict(case=case, turns=turns, trials=len(data), summary={
                    key: [round(fn(values), 3) for fn in (statistics.median, min, max)]
                    for key in ("control_key_ms", "key_ms", "staged_to_publish_ms", "staged_to_judge_ms",
                                "publish_to_judge_ms", "reply_to_judge_ms", "checkpoint_bytes",
                                "transcript_growth_bytes", "appendable_suffix_bytes", "worker_ack_ms")
                    if (values := [row[key] for row in data if row[key] is not None])
                }, key_delivered_during_write=sum(row["key_delivered_during_write"] for row in data),
                    visible_during_write=sum(row["visible_during_write"] for row in data))), flush=True)


if __name__ == "__main__":
    main()
