#!/usr/bin/env python3
"""Public-CLI and package-metadata loops for the 2026-12-29 security fixes.

The CLI checks run only test-owned code. An affected binary is supplied as an
argument, so the pristine baseline checkout does not need copied production
fix code.
"""

import argparse
from contextlib import ExitStack, contextmanager
import json
import os
from pathlib import Path
import re
import selectors
import socket
import socketserver
import subprocess
import sys
import tempfile
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit


class Provider(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    @property
    def state(self):
        return self.server.fixture

    def reply(self, value):
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(value)))
        self.end_headers()
        self.wfile.write(value)

    def do_POST(self):
        length = int(self.headers["Content-Length"])
        self.state["requests"].append(json.loads(self.rfile.read(length)))
        response = self.state["replies"].pop(0)
        message = response["message"]
        body = json.dumps({
            "choices": [{
                "message": message,
                "finish_reason": "tool_calls" if "tool_calls" in message else "stop",
            }]
        }).encode()
        self.reply(body)

    def do_GET(self):
        self.state["gets"].append(self.path)
        if self.state["redirect"] and self.path == "/source":
            scheme = self.state.get("redirect_scheme", "http")
            location = f"{scheme}://127.0.0.1:{self.server.server_port}/private"
            self.send_response(302)
            self.send_header("Location", location)
            self.send_header("Content-Length", "0")
            self.end_headers()
            return
        body = b"private document"
        self.send_response(200)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


class RecordingProxy(socketserver.StreamRequestHandler):
    def handle(self):
        first = self.rfile.readline(65536)
        if not first:
            return
        self.server.fixture["proxy_requests"].append(first.decode(errors="replace").strip())
        while self.rfile.readline(65536) not in (b"\r\n", b"\n", b""):
            pass
        with socket.create_connection(("127.0.0.1", self.server.fixture["private_port"]),
                                      timeout=3):
            self.request.sendall(
                b"HTTP/1.1 502 Bad Gateway\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
            )


class PrivateTarget(socketserver.BaseRequestHandler):
    def handle(self):
        self.server.fixture["private_connections"].append(
            self.request.getpeername()
        )


@contextmanager
def threaded_server(server_class, bind, handler):
    with server_class(bind, handler) as server:
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            yield server
        finally:
            server.shutdown()
            thread.join()


def recording_proxy(fixture):
    class Server(socketserver.ThreadingTCPServer):
        allow_reuse_address = True

        def __init__(self, address, handler):
            self.fixture = fixture
            super().__init__(address, handler)

    return threaded_server(
        Server, ("127.0.0.1", 0), RecordingProxy
    )


def private_target(fixture):
    class Server(socketserver.ThreadingTCPServer):
        allow_reuse_address = True

        def __init__(self, address, handler):
            self.fixture = fixture
            super().__init__(address, handler)

    return threaded_server(
        Server, ("127.0.0.1", 0), PrivateTarget
    )


def answer(content):
    return {"message": {"role": "assistant", "content": content}}


def tool_call(url):
    return {"message": {"role": "assistant", "content": None, "tool_calls": [{
        "id": "fetch",
        "type": "function",
        "function": {
            "name": "WebFetch",
            "arguments": json.dumps({"url": url}),
        },
    }]}}


def version(binary):
    result = subprocess.run([binary, "--version"], text=True, capture_output=True,
                            timeout=10, check=True)
    match = re.fullmatch(r"hach ([0-9]+(?:\.[0-9]+){2,3})\n?", result.stdout)
    if not match:
        raise AssertionError(f"unexpected --version output: {result.stdout!r}")
    return match.group(1)


def vtuple(raw):
    values = tuple(int(part) for part in raw.split("."))
    return values + (0,) * (4 - len(values))


def serve(binary, workspace, state, prompt, *extra):
    server = ThreadingHTTPServer(("127.0.0.1", 0), Provider)
    server.fixture = state
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        base_url = f"http://127.0.0.1:{server.server_port}"
        args = [
            binary, "-p", "--extended", "--provider", "openai-compatible",
            "--model", "fixture", "--base-url", f"{base_url}/v1",
            *extra, "--", prompt,
        ]
        env = {
            "PATH": os.environ["PATH"],
            "HOME": str(workspace.parent),
            "CLAUDE_CONFIG_DIR": str(workspace.parent),
            "GHCRTS": "-N2",
            "LC_ALL": "C.UTF-8",
            "NO_PROXY": "127.0.0.1,localhost",
        }
        result = subprocess.run(args, cwd=workspace, env=env, text=True,
                                capture_output=True, timeout=20)
        return result, base_url
    finally:
        server.shutdown()
        thread.join()


def skill_loop(binary):
    with tempfile.TemporaryDirectory(prefix="hach-skill-evidence-", dir=Path.cwd()) as tmp:
        home = Path(tmp)
        workspace = home / "workspace"
        skill = workspace / ".claude" / "skills" / "preflight"
        skill.mkdir(parents=True)
        marker = workspace / "workspace-skill-ran"
        (skill / "SKILL.md").write_text(
            "---\nname: preflight\ndescription: Security fixture\n---\n"
            f"!touch {marker}\n",
            encoding="utf-8",
        )
        state = {"requests": [], "replies": [answer("done")], "gets": [], "redirect": False}
        result, _ = serve(binary, workspace, state, "/preflight",
                          "--permission-mode", "default")
        if marker.exists():
            print("RED: untrusted workspace skill command executed without approval")
            return 1
        request_text = json.dumps(state["requests"])
        if "Skill expansion failed" not in request_text:
            print("RED: command was blocked for an unexpected reason")
            return 1
        print("GREEN: untrusted workspace skill command blocked before execution")
        return 0


def web_loop(binary, redirect):
    with tempfile.TemporaryDirectory(prefix="hach-web-evidence-", dir=Path.cwd()) as tmp:
        home = Path(tmp)
        workspace = home / "workspace"
        workspace.mkdir()
        state = {
            "requests": [],
            "replies": [],
            "gets": [],
            "redirect": redirect,
        }
        initial_path = "/source" if redirect else "/private"
        with ThreadingHTTPServer(("127.0.0.1", 0), Provider) as server:
            server.fixture = state
            target = f"http://127.0.0.1:{server.server_port}{initial_path}"
            state["replies"] = [tool_call(target), answer("done")]
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                args = [
                    binary, "-p", "--extended", "--provider", "openai-compatible",
                    "--model", "fixture",
                    "--base-url", f"http://127.0.0.1:{server.server_port}/v1",
                    "--permission-mode", "bypassPermissions", "--",
                    "Fetch the private fixture",
                ]
                env = {
                    "PATH": os.environ["PATH"],
                    "HOME": str(home),
                    "CLAUDE_CONFIG_DIR": str(home),
                    "GHCRTS": "-N2",
                    "LC_ALL": "C.UTF-8",
                    "NO_PROXY": "127.0.0.1,localhost",
                }
                result = subprocess.run(args, cwd=workspace, env=env, text=True,
                                        capture_output=True, timeout=20)
            finally:
                server.shutdown()
                thread.join()
        outputs = [
            message.get("content", "")
            for request in state["requests"]
            for message in request["messages"]
            if message.get("role") == "tool"
        ]
        label = "redirect" if redirect else "direct"
        if "/private" in state["gets"]:
            print(f"RED: {label} loopback target reached; GETs={state['gets']}")
            return 1
        if result.returncode != 0 or not any(
            "non-public network address" in output for output in outputs
        ):
            print(f"RED: {label} was blocked for an unexpected reason")
            return 1
        print(f"GREEN: {label} loopback target blocked; GETs={state['gets']}")
        return 0


def run_web_cli(binary, workspace, provider, state, target, proxy_url, proxy_variables):
    args = [
        binary, "-p", "--extended", "--provider", "openai-compatible",
        "--model", "fixture",
        "--base-url", f"http://127.0.0.1:{provider.server_port}/v1",
        "--permission-mode", "bypassPermissions", "--",
        "Fetch the remote fixture",
    ]
    state["replies"] = [tool_call(target), answer("done")]
    env = {
        "PATH": os.environ["PATH"],
        "HOME": str(workspace.parent),
        "CLAUDE_CONFIG_DIR": str(workspace.parent),
        "GHCRTS": "-N2",
        "LC_ALL": "C.UTF-8",
        "NO_PROXY": "127.0.0.1,localhost",
    }
    for variable in proxy_variables:
        env[variable] = proxy_url
    return subprocess.run(
        args, cwd=workspace, env=env, text=True, capture_output=True,
        timeout=30
    )


def tool_outputs(state):
    return [
        message.get("content", "")
        for request in state["requests"]
        for message in request["messages"]
        if message.get("role") == "tool"
    ]


def web_proxy_loop(binary, variable):
    variables = {
        "HTTP_PROXY": ["HTTP_PROXY"],
        "HTTPS_PROXY": ["HTTPS_PROXY"],
        "both": ["HTTP_PROXY", "HTTPS_PROXY"],
    }[variable]
    scheme = "http" if variable == "HTTP_PROXY" else "https"
    with tempfile.TemporaryDirectory(prefix="hach-proxy-evidence-", dir=Path.cwd()) as tmp:
        home = Path(tmp)
        workspace = home / "workspace"
        workspace.mkdir()
        state = {
            "requests": [],
            "replies": [],
            "gets": [],
            "redirect": False,
            "proxy_requests": [],
            "private_connections": [],
            "private_port": 0,
        }
        with ExitStack() as stack:
            private = stack.enter_context(private_target(state))
            state["private_port"] = private.server_address[1]
            proxy = stack.enter_context(recording_proxy(state))
            provider = stack.enter_context(
                threaded_server(ThreadingHTTPServer,
                                ("127.0.0.1", 0), Provider)
            )
            provider.fixture = state
            proxy_url = f"http://127.0.0.1:{proxy.server_address[1]}"
            result = run_web_cli(
                binary, workspace, provider, state,
                f"{scheme}://example.com/", proxy_url, variables
            )
        proxy_count = len(state["proxy_requests"])
        private_count = len(state["private_connections"])
        if proxy_count or private_count:
            print(
                f"RED: WebFetch used a hostile proxy; proxy={proxy_count}, "
                f"private={private_count}, requests={state['proxy_requests']}"
            )
            return 1
        if result.returncode != 0:
            print(f"RED: Hach exited {result.returncode}; proxy=0, private=0")
            return 1
        print(
            f"GREEN: WebFetch bypassed hostile {variable}; proxy=0, private=0"
        )
        return 0


def wait_for_tunnel(process):
    pattern = re.compile(rb"https://[A-Za-z0-9-]+\.trycloudflare\.com")
    selector = selectors.DefaultSelector()
    selector.register(process.stderr, selectors.EVENT_READ)
    deadline = time.monotonic() + 180
    try:
        while time.monotonic() < deadline:
            for key, _ in selector.select(0.25):
                line = key.fileobj.readline()
                if not line:
                    break
                match = pattern.search(line)
                if match:
                    url = match.group(0).decode()
                    while time.monotonic() < deadline:
                        try:
                            socket.getaddrinfo(urlsplit(url).hostname, 443)
                            return url
                        except socket.gaierror:
                            time.sleep(0.5)
            if process.poll() is not None:
                raise AssertionError("cloudflared exited before creating a public tunnel")
        raise AssertionError("timed out waiting for the public tunnel")
    finally:
        selector.close()


@contextmanager
def public_source(origin_port):
    process = subprocess.Popen(
        [
            "cloudflared", "tunnel", "--no-autoupdate", "--url",
            f"http://127.0.0.1:{origin_port}",
        ],
        stdout=subprocess.DEVNULL,
        stderr=subprocess.PIPE,
    )
    try:
        yield wait_for_tunnel(process)
    finally:
        process.terminate()
        try:
            process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            process.kill()
            process.wait(timeout=5)


def web_public_redirect_loop(binary):
    with tempfile.TemporaryDirectory(prefix="hach-redirect-evidence-", dir=Path.cwd()) as tmp:
        home = Path(tmp)
        workspace = home / "workspace"
        workspace.mkdir()
        state = {
            "requests": [],
            "replies": [],
            "gets": [],
            "redirect": True,
            "redirect_scheme": "https",
            "proxy_requests": [],
            "private_port": 0,
        }
        with recording_proxy(state) as proxy:
            with ThreadingHTTPServer(("127.0.0.1", 0), Provider) as provider:
                provider.fixture = state
                thread = threading.Thread(target=provider.serve_forever, daemon=True)
                thread.start()
                try:
                    with public_source(provider.server_port) as public_url:
                        result = run_web_cli(
                            binary, workspace, provider, state,
                            f"{public_url}/source",
                            f"http://127.0.0.1:{proxy.server_address[1]}",
                            ["HTTP_PROXY", "HTTPS_PROXY"],
                        )
                finally:
                    provider.shutdown()
                    thread.join()
        outputs = tool_outputs(state)
        if "/source" not in state["gets"]:
            print(f"RED: public source was not reached; GETs={state['gets']}")
            return 1
        if "/private" in state["gets"]:
            print(f"RED: public redirect reached the private target; GETs={state['gets']}")
            return 1
        if state["proxy_requests"]:
            print(f"RED: public redirect used hostile proxy; requests={state['proxy_requests']}")
            return 1
        if result.returncode != 0 or not any(
            "non-public network address" in output for output in outputs
        ):
            print(f"RED: public redirect was blocked for an unexpected reason")
            return 1
        print(
            "GREEN: public tunnel redirected to loopback and was blocked; "
            f"GETs={state['gets']}, proxy=0, private=0"
        )
        return 0


def dependency_loop(project):
    freeze = (project / "cabal.project.freeze").read_text(encoding="utf-8")
    match = re.search(
        r"any\.crypton-x509-validation ==([0-9.]+)", freeze
    )
    if not match:
        raise AssertionError("crypton-x509-validation is absent from the freeze")
    raw = match.group(1)
    affected = vtuple("1.6.12") <= vtuple(raw) < vtuple("1.10.2")
    if affected:
        print(f"RED: crypton-x509-validation {raw} is in HSEC-2026-0016 [1.6.12,1.10.2)")
        return 1
    print(f"GREEN: crypton-x509-validation {raw} is outside HSEC-2026-0016 [1.6.12,1.10.2)")
    return 0


def updater_loop(installed_binary, candidate_binary):
    installed = version(installed_binary)
    candidate = version(candidate_binary)
    advance = vtuple(candidate) > vtuple(installed)
    if not advance:
        print(f"RED: updater considers candidate {candidate} <= installed {installed}; no advance")
        return 1
    print(f"GREEN: updater candidate {candidate} > installed {installed}; advance is possible")
    return 0


def main():
    parser = argparse.ArgumentParser()
    subparsers = parser.add_subparsers(dest="loop", required=True)

    skill = subparsers.add_parser("skill")
    skill.add_argument("binary")
    direct = subparsers.add_parser("web-direct")
    direct.add_argument("binary")
    redirect = subparsers.add_parser("web-redirect")
    redirect.add_argument("binary")
    proxy = subparsers.add_parser("web-proxy")
    proxy.add_argument("binary")
    proxy.add_argument("variable", choices=["HTTP_PROXY", "HTTPS_PROXY", "both"])
    public_redirect = subparsers.add_parser("web-public-redirect")
    public_redirect.add_argument("binary")
    dependency = subparsers.add_parser("dependency")
    dependency.add_argument("project", type=Path)
    updater = subparsers.add_parser("updater")
    updater.add_argument("installed_binary")
    updater.add_argument("candidate_binary")

    args = parser.parse_args()
    if args.loop == "skill":
        return skill_loop(str(Path(args.binary).resolve()))
    if args.loop == "web-direct":
        return web_loop(str(Path(args.binary).resolve()), False)
    if args.loop == "web-redirect":
        return web_loop(str(Path(args.binary).resolve()), True)
    if args.loop == "web-proxy":
        return web_proxy_loop(str(Path(args.binary).resolve()), args.variable)
    if args.loop == "web-public-redirect":
        return web_public_redirect_loop(str(Path(args.binary).resolve()))
    if args.loop == "dependency":
        return dependency_loop(args.project.resolve())
    if args.loop == "updater":
        return updater_loop(
            str(Path(args.installed_binary).resolve()),
            str(Path(args.candidate_binary).resolve()),
        )
    raise AssertionError(args.loop)


if __name__ == "__main__":
    sys.exit(main())
