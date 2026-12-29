#!/usr/bin/env python3
"""Drive retry recovery, exhaustion, and cancellation in the public TUI."""

import argparse
import json
import os
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import shlex
import shutil
import socket
import ssl
import struct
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
        if self.server.mode == "socket-reset" and len(self.server.attempts) < 4:
            self.connection.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
            self.close_connection = True
        elif self.server.mode == "http-error":
            self.reply({"error": {"message": "Fixture rejected request"}}, 401)
        elif self.server.mode == "tls-reset":
            self.reply({"choices": [{"message": {"role": "assistant", "content": "Recovered after TLS reset."},
                                     "finish_reason": "stop"}]})
        elif self.server.mode in ("recover", "socket-reset") and len(self.server.attempts) == 4:
            self.reply({"id": "fixture", "choices": [{"message": {"role": "assistant",
                         "content": "Recovered on retry three."}, "finish_reason": "stop"}]})
        else:
            self.close_connection = True


class TLSServer(ThreadingHTTPServer):
    def configure(self, directory):
        def openssl(*args):
            subprocess.run(["openssl", *args], cwd=directory, check=True, capture_output=True)

        openssl("req", "-new", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                "-subj", "/CN=Fixture CA", "-keyout", "ca.key", "-out", "ca.pem",
                "-addext", "basicConstraints=critical,CA:TRUE")
        openssl("req", "-new", "-newkey", "rsa:2048", "-nodes", "-subj", "/CN=localhost",
                "-keyout", "server.key", "-out", "server.csr")
        root = Path(directory)
        (root / "ext").write_text("subjectAltName=DNS:localhost\nextendedKeyUsage=serverAuth\n")
        openssl("x509", "-req", "-in", "server.csr", "-CA", "ca.pem", "-CAkey", "ca.key",
                "-CAcreateserial", "-extfile", "ext", "-days", "1", "-out", "server.pem")
        self.context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        self.context.minimum_version = ssl.TLSVersion.TLSv1_3
        self.context.load_cert_chain(root / "server.pem", root / "server.key")
        self.handshakes = 0
        self.reset_next = False
        return str(root / "ca.pem")

    def get_request(self):
        conn, addr = super().get_request()
        self.handshakes += 1
        if self.reset_next:
            self.reset_next = False
            try:
                conn.settimeout(5)
                assert conn.recv(1) == b"\x16", "expected a TLS handshake"
                conn.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
            finally:
                conn.close()
            raise ConnectionResetError("fixture reset the handshake")
        return self.context.wrap_socket(conn, server_side=True), addr


def journey(binary, provider, mode):
    bad_cert = mode == "untrusted-certificate"
    use_tls = bad_cert or mode in ("tls-reset", "socket-reset")
    server_type = TLSServer if use_tls else ThreadingHTTPServer
    with tempfile.TemporaryDirectory(prefix="hach-retry-") as home, \
            server_type(("127.0.0.1", 0), Fixture) as server:
        if use_tls:
            cert = server.configure(home)
        server.attempts = []
        server.mode = mode
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        env = {key: os.environ[key] for key in ("PATH", "LANG", "LC_ALL", "TMPDIR")
               if key in os.environ}
        env.update(HOME=home, XDG_CACHE_HOME=home, GHCRTS="-N2", TERM="xterm-256color",
                   OPENROUTER_API_KEY="fixture")
        if use_tls and not bad_cert:
            env["SSL_CERT_FILE"] = cert
            env["SYSTEM_CERTIFICATE_PATH"] = cert
        workspace = Path(home) / "workspace"
        workspace.mkdir()
        socket = "tmux.sock"

        def tmux(*args, check=True):
            return subprocess.run(["tmux", "-S", socket, "-f", "/dev/null", "-u", *args],
                                  cwd=workspace, env=env, check=check, capture_output=True,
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
            base_url = (f"https://localhost:{server.server_port}" if use_tls else
                        f"http://127.0.0.1:{server.server_port}")
            argv = [binary, "--provider", provider, "--base-url",
                    base_url + "/v1", "--model", "fixture"]
            if use_tls and not bad_cert:
                argv = ["/usr/bin/env", f"SSL_CERT_FILE={cert}",
                        f"SYSTEM_CERTIFICATE_PATH={cert}", *argv]
            tmux("new-session", "-d", "-x", "120", "-y", "32", shlex.join(argv))
            wait("Prompt (Active)")
            if use_tls:
                previous = server.handshakes
                server.reset_next = mode == "tls-reset"
            tmux("send-keys", "-l", "Retry this fixture request.")
            tmux("send-keys", "Enter")
            if mode == "cancel":
                wait("retrying in 2s (2/3)")
                tmux("send-keys", "C-c")
                wait("error: Turn cancelled")
                time.sleep(2.1)  # Cross the next scheduled retry; no POST should arrive.
                assert len(server.attempts) == 2, server.attempts
            elif mode == "tls-reset":
                pane = wait("Recovered after TLS reset.")
                assert "retrying in 1s (1/3)" in pane and len(server.attempts) == 1, pane
                assert server.handshakes == previous + 2, (previous, server.handshakes)
            elif bad_cert:
                pane = wait("request failed: InternalException")
                assert "retrying in" not in pane and not server.attempts, pane
                assert server.handshakes == previous + 1, (previous, server.handshakes)
            elif mode == "http-error":
                pane = wait("Fixture rejected request")
                assert "retrying in" not in pane and len(server.attempts) == 1, pane
            else:
                pane = wait("Recovered on retry three." if mode != "exhaust" else "NoResponseDataReceived")
                assert len(server.attempts) == 4, pane
                assert len({body for _, body in server.attempts}) == 1, "pending request changed"
                times = [stamp for stamp, _ in server.attempts]
                gaps = [b - a for a, b in zip(times, times[1:])]
                for i, (delay, gap) in enumerate(zip((1, 2, 4), gaps), 1):
                    assert gap >= delay - 0.1, gaps
                    assert f"retrying in {delay}s ({i}/3)" in pane, pane
                print("\n".join(line.strip() for line in pane.splitlines()
                                if "retrying in" in line or "retry three." in line
                                or "NoResponseDataReceived" in line))
            if use_tls:
                print(f"PASS {provider}: {mode} ({server.handshakes - previous} handshakes, "
                      f"{len(server.attempts)} HTTP POSTs)", flush=True)
            else:
                print(f"PASS {provider}: {mode} ({len(server.attempts)} requests)", flush=True)
        finally:
            tmux("kill-server", check=False)
            server.shutdown()
            thread.join()


if __name__ == "__main__":
    providers = ("openrouter", "openai-compatible")
    modes = ("recover", "exhaust", "cancel", "http-error", "untrusted-certificate",
             "tls-reset", "socket-reset")
    parser = argparse.ArgumentParser()
    parser.add_argument("binary")
    parser.add_argument("--provider", choices=providers)
    parser.add_argument("--mode", choices=modes)
    args = parser.parse_args()
    if not ssl.HAS_TLSv1_3:
        sys.exit(f"The TLS fixture requires Python with TLS 1.3; this interpreter uses {ssl.OPENSSL_VERSION}. "
                 "On macOS use a Homebrew or python.org Python instead of /usr/bin/python3.")
    binary = str(Path(shutil.which(args.binary)).resolve())
    for provider in ((args.provider,) if args.provider else providers):
        for mode in ((args.mode,) if args.mode else modes):
            journey(binary, provider, mode)
