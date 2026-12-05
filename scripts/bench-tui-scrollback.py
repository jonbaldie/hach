#!/usr/bin/env python3
"""Time public scrollback and fixture-worker redraws in a 100x30 tmux pane."""

import argparse
import json
import os
import shlex
import statistics
import subprocess
import tempfile
import time
from contextlib import nullcontext
from pathlib import Path
from runpy import run_path


scroll = run_path(str(Path(__file__).with_name("repro-tui-scroll.py")))
Terminal, Gate, Turn, fixture = (scroll[name] for name in ("Terminal", "Gate", "Turn", "fixture"))
LAST = "LAST-SENTINEL"
LATEST = "↓ Latest"
PROMPT = "Bench fixture worker"
ANSWER = "WORKER-COMPLETE"
SIZES = (100, 1000, 4000)


def save_fixture(home, count):
    sessions = home / ".agents/sessions"
    sessions.mkdir(parents=True)
    (sessions / "bench.meta.json").write_text(json.dumps({
        "id": "bench", "created_at": "2026-12-04T00:00:00Z",
        "model": "fixture", "turns": count // 2, "provider": "openrouter",
    }))
    with (sessions / "bench.jsonl").open("w") as output:
        for i in range(count):
            content = (f"Item {i:04d}. " + "Fixture transcript content for a wrapped line. " * 6).rstrip()
            if i == count - 1:
                content += "\n" + LAST
            print(json.dumps({"role": "user" if i % 2 == 0 else "assistant", "content": content}), file=output)


def wait_output(output, marker, start):
    deadline = time.monotonic() + 8
    data = bytearray()
    expected = marker.encode()
    while True:
        data.extend(output.read())
        if expected in data:
            return (time.monotonic_ns() - start) / 1e6
        if time.monotonic() >= deadline:
            raise TimeoutError(f"tmux did not emit {marker!r}: {bytes(data[-500:])!r}")
        time.sleep(0.0005)


def measure(output, action, marker):
    output.seek(0, os.SEEK_END)
    start = time.monotonic_ns()
    action()
    return wait_output(output, marker, start)


def transcript(pane):
    return [row for row in pane.transcript if LATEST not in row]


def run(binary, size, saved_only, profile=None):
    endpoint = nullcontext() if saved_only else fixture()
    with tempfile.TemporaryDirectory(prefix="hach-398-") as tmp, endpoint as server:
        home = Path(tmp)
        terminal = Terminal(str(binary), home, server.url if server else "http://127.0.0.1:1", "bench")
        save_fixture(terminal.workspace, size)
        with terminal.open("--session-id", "bench", "--mouse"):
            terminal.tmux("resize-window", "-x", "100", "-y", "30")
            bottom = terminal.wait(lambda p: p.bottom(LAST) and len(p.text.splitlines()) == 30, LAST)
            terminal.key("Tab")
            terminal.wait(lambda p: "Transcript (Active)" in p.text and p.bottom(LAST), "transcript focus")
            log = home / "output"
            log.touch()
            terminal.tmux("pipe-pane", f"cat >> {shlex.quote(str(log))}")
            with log.open("rb", buffering=0) as output:
                sampler = None
                if profile is not None:
                    pid = terminal.tmux("display-message", "-p", "#{pane_pid}").strip()
                    sampler = subprocess.Popen(["/usr/bin/sample", pid, "3", "1", "-file", str(profile)])
                entry, tail = [], []
                for _ in range(46 if profile is not None else 6):
                    entry.append(measure(output, lambda: terminal.wheel(up=True), LATEST))
                    above = terminal.capture()
                    near_tail = f"Item {size - 2:04d}."
                    assert 1 <= above.row(near_tail) - bottom.row(near_tail) <= 3, above.text
                    tail.append(measure(output, lambda: terminal.key("End"), LAST))
                    assert terminal.capture().bottom(LAST), terminal.last.text
                if sampler is not None:
                    assert sampler.wait(timeout=6) == 0

                worker = {} if saved_only else measure_worker(terminal, server, output)
                terminal.quit()
                assert terminal.tmux("display-message", "-p", "#{pane_dead_status}").strip() == "0"
    return {"items": size, "cold_entry": entry[:1], "entry": entry[1:], "end": tail[1:]} | worker


def measure_worker(terminal, server, output):
    terminal.key("Tab")
    initial, fetch, answer = Gate(), Gate(), Gate()
    server.turns[PROMPT] = Turn(ANSWER, before_tool="WORKER-TEXT", fetch_gate=fetch,
                                answer_gate=answer, before_tool_gate=initial)
    terminal.submit(PROMPT)
    terminal.at_gate(initial, lambda p: "Thinking..." in p.text, "held fixture request")
    terminal.wheel(up=True, count=7)
    anchor = terminal.after_keys()
    assert LATEST in anchor.text and not anchor.shows("Thinking..."), anchor.text
    redraw = measure(output, initial.released.set, "running WebFetch")
    terminal.at_gate(fetch, lambda p: "running WebFetch" in p.text, "fixture tool")
    assert transcript(terminal.last) == transcript(anchor), terminal.last.text
    result = measure(output, fetch.released.set, "thinking...")
    terminal.at_gate(answer, lambda p: "thinking..." in p.text, "fixture after tool completion")
    assert transcript(terminal.last) == transcript(anchor), terminal.last.text
    done = measure(output, answer.released.set, "✔ ready")
    finished = terminal.wait(lambda p: "✔ ready" in p.text, "fixture turn completion")
    assert transcript(finished) == transcript(anchor), finished.text
    terminal.key("Tab", "End")
    terminal.wait(lambda p: p.bottom(ANSWER) and LATEST not in p.text, "answer at live tail")
    return {"tool_start": [redraw], "tool_finish": [result], "turn_finish": [done]}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binaries", nargs="+", type=Path)
    parser.add_argument("--rounds", type=int, default=6)
    parser.add_argument("--profile", type=Path)
    parser.add_argument("--saved-only", action="store_true", help="skip the loopback worker fixture")
    args = parser.parse_args()
    if args.profile is not None:
        print(json.dumps(run(args.binaries[0].resolve(), max(SIZES), args.saved_only, args.profile)))
        return
    results = []
    for i in range(args.rounds):
        sizes = SIZES[i % len(SIZES):] + SIZES[:i % len(SIZES)]
        binaries = args.binaries if i % 2 == 0 else list(reversed(args.binaries))
        for size in sizes:
            for binary in binaries:
                row = run(binary.resolve(), size, args.saved_only) | {"binary": str(binary)}
                results.append(row)
                print(json.dumps(row), flush=True)
    for binary in args.binaries:
        for size in SIZES:
            rows = [row for row in results if row["binary"] == str(binary) and row["items"] == size]
            for key in rows[0].keys() - {"items", "binary"}:
                values = [value for row in rows for value in row[key]]
                print(binary.name, size, key, len(values), "median/range",
                      *(round(x, 2) for x in (statistics.median(values), min(values), max(values))))


if __name__ == "__main__":
    main()
