#!/usr/bin/env python3
"""Drive retry recovery, exhaustion, and cancellation in the public TUI."""

import json
import os
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import tempfile
from threading import Thread
import time


class Fixture(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def reply(self, value, status=200):
        data = json.dumps(value).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        self.reply({"data": []})

    def do_POST(self):
        if self.path != "/v1/chat/completions":
            self.reply({}, 404)
            return
        body = self.rfile.read(int(self.headers["Content-Length"]))
        self.server.attempts.append((time.monotonic(), body))
        if self.server.mode == "http-error":
            self.reply({"error": {"message": "Fixture rejected request"}}, 401)
        elif self.server.mode == "recover" and len(self.server.attempts) == 4:
            self.reply({"id": "fixture", "choices": [{"message": {"role": "assistant",
                         "content": "Recovered on retry three."}, "finish_reason": "stop"}]})
        else:
            self.close_connection = True


def journey(binary, provider, mode):
    with tempfile.TemporaryDirectory(prefix="hach-retry-") as home, \
            ThreadingHTTPServer(("127.0.0.1", 0), Fixture) as server:
        server.attempts = []
        server.mode = mode
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        env = {key: os.environ[key] for key in ("PATH", "LANG", "LC_ALL", "TMPDIR")
               if key in os.environ}
        env.update(HOME=home, XDG_CACHE_HOME=home, GHCRTS="-N2", TERM="xterm-256color",
                   OPENROUTER_API_KEY="fixture")
        socket = str(Path(home) / "tmux.sock")

        def tmux(*args, check=True):
            return subprocess.run(["tmux", "-S", socket, "-f", "/dev/null", "-u", *args],
                                  cwd=home, env=env, check=check, capture_output=True,
                                  encoding="utf-8", timeout=5).stdout

        def wait(text):
            deadline = time.monotonic() + 12
            while True:
                pane = tmux("capture-pane", "-p")
                if text in pane:
                    return pane
                assert time.monotonic() < deadline, f"missing {text!r}:\n{pane}"
                time.sleep(0.05)

        try:
            argv = [binary, "--provider", provider, "--base-url",
                    f"http://127.0.0.1:{server.server_port}/v1", "--model", "fixture"]
            tmux("new-session", "-d", "-x", "120", "-y", "32", shlex.join(argv))
            wait("Prompt (Active)")
            tmux("send-keys", "-l", "Retry this fixture request.")
            tmux("send-keys", "Enter")
            if mode == "cancel":
                wait("retrying in 2s (2/3)")
                tmux("send-keys", "C-c")
                wait("Turn cancelled by user.")
                time.sleep(2.1)  # Cross the next scheduled retry; no POST should arrive.
                assert len(server.attempts) == 2, server.attempts
            elif mode == "http-error":
                pane = wait("Fixture rejected request")
                assert "retrying in" not in pane and len(server.attempts) == 1, pane
            else:
                pane = wait("Recovered on retry three." if mode == "recover" else "NoResponseDataReceived")
                assert len(server.attempts) == 4, pane
                assert len({body for _, body in server.attempts}) == 1, "pending request changed"
                times = [stamp for stamp, _ in server.attempts]
                gaps = [b - a for a, b in zip(times, times[1:])]
                for i, (delay, gap) in enumerate(zip((1, 2, 4), gaps), 1):
                    assert delay - 0.1 <= gap <= delay + 1, gaps
                    assert f"retrying in {delay}s ({i}/3)" in pane, pane
                print("\n".join(line.strip() for line in pane.splitlines()
                                if "retrying in" in line or "retry three." in line
                                or "NoResponseDataReceived" in line))
            print(f"PASS {provider}: {mode} ({len(server.attempts)} requests)", flush=True)
        finally:
            tmux("kill-server", check=False)
            server.shutdown()
            thread.join()


if __name__ == "__main__":
    binary = str(Path(shutil.which(sys.argv[1])).resolve())
    for provider in ("openrouter", "openai-compatible"):
        for mode in ("recover", "exhaust", "cancel", "http-error"):
            journey(binary, provider, mode)
