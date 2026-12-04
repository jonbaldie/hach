#!/usr/bin/env python3
"""Measure draft echo in a 90x24 tmux pane and verify exact submission."""
import argparse
import math
import os
from pathlib import Path
import runpy
import statistics
import subprocess
import tempfile
import time

scroll = runpy.run_path(str(Path(__file__).with_name("repro-tui-scroll.py")))
Terminal, Turn, fixture = (scroll[name] for name in ("Terminal", "Turn", "fixture"))
SIZES = (512, 1024, 2048, 4096)
KEY_SAMPLES = 20


def marker(terminal, char, visible=True):
    deadline = time.monotonic() + 10
    while True:
        if any(char in row for row in terminal.capture().prompt) == visible:
            return time.monotonic()
        if time.monotonic() >= deadline:
            raise RuntimeError(f"timed out waiting for {char!r} (visible={visible})")
        time.sleep(0.001)


def trial(binary, server, size, profile):
    value = "x" * (size - 1) + "@"
    with tempfile.TemporaryDirectory(prefix="hach-draft-") as home:
        terminal = Terminal(str(binary), Path(home), server.url, "draft")
        with terminal.open():
            if profile:
                pid = terminal.tmux("display-message", "-p", "#{pane_pid}").strip()
                sampler = subprocess.Popen(["/usr/bin/sample", pid, "1", "1", "-file", str(profile)])
            start = time.monotonic()
            terminal.type(value)
            burst = (marker(terminal, "@") - start) * 1000
            if profile and sampler.wait(timeout=10) != 0:
                raise RuntimeError("sample failed")
            single = []
            for _ in range(KEY_SAMPLES):
                start = time.monotonic()
                terminal.type("!")
                single.append((marker(terminal, "!") - start) * 1000)
                terminal.key("BSpace")
                marker(terminal, "!", visible=False)
            server.turns = {value: Turn("EXACT INPUT CONFIRMED")}
            terminal.key("Enter")
            terminal.wait(lambda pane: pane.shows("EXACT INPUT CONFIRMED"), "exact fixture prompt match")
            terminal.quit()
    return burst, sorted(single)[math.ceil(0.95 * len(single)) - 1]


def verify_cursor(terminal, pane, text, columns):
    row, col = next((i, line.index(text)) for i, line in enumerate(pane.text.splitlines()) if text in line)
    cursor = terminal.tmux("display-message", "-p", "#{cursor_x} #{cursor_y}").strip()
    expected = f"{col + columns} {row}"
    if cursor != expected:
        raise RuntimeError(f"expected cursor at {expected}, found {cursor}")


def verify_editing(binary, server):
    prefix = "HEAD" + "x" * 600
    draft = prefix + "ae\u0301b@"
    expected = prefix + "a界b@"
    with tempfile.TemporaryDirectory(prefix="hach-draft-edit-") as home:
        terminal = Terminal(str(binary), Path(home), server.url, "draft-edit")
        with terminal.open():
            terminal.type(draft)
            marker(terminal, "@")
            terminal.key("Home")
            pane = terminal.wait(lambda p: any("HEAD" in row for row in p.prompt), "the draft start")
            verify_cursor(terminal, pane, "HEAD", 0)
            terminal.tmux("resize-window", "-x", "44", "-y", "24")
            terminal.wait(lambda pane: any("HEAD" in row for row in pane.prompt) and
                          all(len(row) <= 44 for row in pane.text.splitlines()), "the narrower pane")
            terminal.key("End")
            marker(terminal, "@")
            terminal.key("Left", "Left", "BSpace")
            terminal.type("界")
            pane = terminal.wait(lambda p: any("a界b@" in row for row in p.prompt), "the whole grapheme replaced")
            verify_cursor(terminal, pane, "a界b@", 3)
            terminal.tmux("resize-window", "-x", "90", "-y", "24")
            pane = terminal.wait(lambda p: any("a界b@" in row for row in p.prompt), "the rewrapped edit")
            verify_cursor(terminal, pane, "a界b@", 3)
            server.turns = {expected: Turn("EDITED DRAFT CONFIRMED")}
            terminal.key("Enter")
            terminal.wait(lambda pane: pane.shows("EDITED DRAFT CONFIRMED"), "exact edited prompt match")

            terminal.type("/cos")
            pane = terminal.wait(lambda p: any("/cost" in row for row in p.prompt), "the /cost completion")
            if "Prompt (Active)" not in pane.text:
                raise RuntimeError("completion lost prompt focus")
            terminal.key("Tab", "Enter")
            terminal.wait(lambda pane: pane.shows("Session Cumulative:"), "the completed /cost command")
            terminal.quit()
    print(f"{binary.parent.name}/{binary.name} resize, caret, grapheme edit, completion=PASS", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("hach", type=Path, nargs="+")
    parser.add_argument("--runs", type=int, default=6)
    parser.add_argument("--profile", type=Path)
    parser.add_argument("--verify-editing", action="store_true")
    args = parser.parse_args()
    binaries = [binary.resolve() for binary in args.hach]
    if any(not os.access(binary, os.X_OK) for binary in binaries):
        parser.error("each argument must name an executable")
    if args.runs < 0:
        parser.error("--runs must be nonnegative")
    if args.profile and len(binaries) != 1:
        parser.error("profile one build at a time")
    sizes = (4096,) if args.profile else SIZES
    runs = 0 if args.profile else args.runs
    results = {(binary, size): [] for binary in binaries for size in sizes}
    print(f"{KEY_SAMPLES} isolated keys per trial, milliseconds, warmup excluded", flush=True)
    with fixture() as server:
        if args.verify_editing:
            for binary in binaries:
                verify_editing(binary, server)
        for run in range(runs + 1):
            order = sizes if run % 2 == 0 else sizes[::-1]
            for size in order:
                for binary in (binaries if run % 2 == 0 else binaries[::-1]):
                    burst, p95 = trial(binary, server, size, args.profile)
                    print(f"{binary.parent.name}/{binary.name} n={size} run={run} "
                          f"burst={burst:.2f} key-p95={p95:.2f} exact=PASS", flush=True)
                    if run:
                        results[binary, size].append((burst, p95))
    for (binary, size), samples in results.items():
        if not samples:
            continue
        print(f"{binary.parent.name}/{binary.name} n={size} "
              + " ".join(f"{label}={statistics.median(values):.2f} [{min(values):.2f}, {max(values):.2f}]"
                         for label, values in zip(("burst", "key-p95"), zip(*samples))))


if __name__ == "__main__":
    main()
