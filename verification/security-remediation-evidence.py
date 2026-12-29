#!/usr/bin/env python3
"""Public-CLI and package-metadata loops for the 2026-12-29 security fixes.

The CLI checks run only test-owned code. An affected binary is supplied as an
argument, so the pristine baseline checkout does not need copied production
fix code.
"""

import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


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
            location = f"http://127.0.0.1:{self.server.server_port}/private"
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
            "NO_PROXY": "*",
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
                    "NO_PROXY": "*",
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
