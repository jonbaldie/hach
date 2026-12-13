#!/usr/bin/python3
"""Run the public ChatGPT plan journey inside the network-disabled fixture image."""

import base64
from collections import deque
from dataclasses import dataclass
import hashlib
import http.client
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import os
from pathlib import Path
import platform
import pty
import pwd
import select
import termios
import secrets
import shutil
import signal
import socket
import ssl
import struct
import subprocess
import sys
import tempfile
import threading
import time
from urllib.parse import parse_qs, urlencode, urlsplit

AUTH = "auth.openai.com"
API = "api.openai.com"
BILLED = "openrouter.ai"
ISSUER = f"https://{AUTH}"
RESOURCE = f"https://{API}/v1"
CA = Path("/etc/ssl/certs/ca-certificates.crt")
HOME = Path("/home/hach-fixture")
AUTH_DIR = HOME / ".hach" / "auth"
RECORD = AUTH_DIR / ".hach-chatgpt-session"
OPENER_PID = HOME / ".fixture-opener-pid"
UID = GID = 10001
CLIENT = "offline-hach-fixture-client"
SUBJECT = "offline-hach-fixture-subject"
MODEL = "fixture-plan-coder"
SCOPES = "openid offline_access resource.invoke chatgpt.tokens.use.direct"
MODELS = ["auth", "models", "chatgpt"]
LOGIN = ["auth", "login", "chatgpt"]


def check(condition, message):
    if not condition:
        raise AssertionError(message)


def b64(data):
    return base64.urlsafe_b64encode(data).rstrip(b"=").decode("ascii")


def openssl(*args, data=None):
    return subprocess.run(["openssl", *args], input=data, stdout=subprocess.PIPE,
                          stderr=subprocess.DEVNULL, check=True).stdout


def tls_context(root):
    ca_key, tls_key, csr, cert, extensions = (
        str(root / name) for name in ("ca.key", "tls.key", "tls.csr", "tls.pem", "tls.ext")
    )
    openssl("req", "-new", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
            "-subj", "/CN=Hach offline fixture CA", "-keyout", ca_key, "-out", str(CA),
            "-addext", "basicConstraints=critical,CA:TRUE",
            "-addext", "keyUsage=critical,keyCertSign,cRLSign")
    openssl("req", "-new", "-newkey", "rsa:2048", "-nodes",
            "-subj", "/CN=Hach offline fixture", "-keyout", tls_key, "-out", csr)
    Path(extensions).write_text(
        "basicConstraints=critical,CA:FALSE\nextendedKeyUsage=serverAuth\n"
        f"subjectAltName=DNS:{AUTH},DNS:{API},DNS:{BILLED}\n"
    )
    openssl("x509", "-req", "-in", csr, "-CA", str(CA), "-CAkey", ca_key,
            "-CAcreateserial", "-extfile", extensions, "-days", "1", "-out", cert)
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(cert, tls_key)
    return context


def browser(url):
    OPENER_PID.write_text(str(os.getpid()))
    if os.environ.get("HACH_FIXTURE_CANCEL_LOGIN"):
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        os.kill(os.getppid(), signal.SIGINT)
        time.sleep(60)
        raise AssertionError("cancelled login left its browser opener running")
    authorize = urlsplit(url)
    check((authorize.scheme, authorize.netloc, authorize.path)
          == ("https", AUTH, "/api/accounts/authorize"), "unexpected browser destination")
    connection = http.client.HTTPSConnection(
        AUTH, context=ssl.create_default_context(cafile=str(CA)), timeout=5
    )
    try:
        connection.request("GET", f"{authorize.path}?{authorize.query}")
        page = connection.getresponse()
        check(page.status == 200, "fixture did not offer consent")
        consent = json.loads(page.read())["consent"]
        connection.request("POST", "/fixture/consent", urlencode({"consent": consent}),
                           {"Content-Type": "application/x-www-form-urlencoded"})
        result = connection.getresponse()
        check(result.status == 302, "fixture did not accept consent")
        callback = urlsplit(result.getheader("Location"))
        result.read()
    finally:
        connection.close()
    check(callback.scheme == "http" and callback.netloc == f"127.0.0.1:{callback.port}"
          and callback.port and callback.path == "/auth/callback", "unexpected callback URL")
    connection = http.client.HTTPConnection("127.0.0.1", callback.port, timeout=5)
    try:
        connection.request("GET", f"{callback.path}?{callback.query}")
        landing = connection.getresponse()
        check(landing.status == 200, "Hach rejected the loopback callback")
        landing.read()
    finally:
        connection.close()
    # xdg-open can remain attached to the browser after delivering the callback.
    time.sleep(60)
    raise AssertionError("completed login left its browser opener running")


@dataclass
class Consent:
    redirect: str
    state: str
    nonce: str
    challenge: str
    ticket: str


class Plan:
    def __init__(self, root):
        self.key = str(root / "identity.key")
        openssl("genpkey", "-algorithm", "RSA", "-pkeyopt", "rsa_keygen_bits:2048",
                "-out", self.key)
        modulus = openssl("rsa", "-in", self.key, "-noout", "-modulus").decode().strip()
        self.jwk = {"kty": "RSA", "kid": "fixture", "alg": "RS256", "use": "sig",
                    "n": b64(bytes.fromhex(modulus.split("=")[1])), "e": "AQAB"}
        self.credentials = set()
        self.consent = None
        self.authorization = None
        self.registered = False
        self.access = self.refresh = None
        self.refresh_count = 0
        self.consent_count = 0
        self.catalog_count = 0
        self.replies = deque()
        self.failures = []
        self.lifetime = 3600
        self.issued = 0.0
        self.scope = SCOPES
        self.reject_refresh = False
        self.error_canary = self.credential("upstream-error")
        self.billed = {service: self.credential(service) for service in ("openai", "openrouter")}

    def credential(self, label):
        value = f"fake-{label}-{secrets.token_hex(16)}"
        self.credentials.add(value)
        return value

    def has_credential(self, data):
        return any(token.encode() in data for token in self.credentials)

    def consent_page(self, query):
        client = CLIENT if self.registered else "dynamic_agent_client"
        check(query["client_id"] == client, "dynamic client was not registered or reused")
        check(query["resource"] == RESOURCE and query["response_type"] == "code",
              "unexpected authorization resource or grant")
        check(set(SCOPES.split()) <= set(query["scope"].split()), "missing requested plan scope")
        check(query["ext_agent_host_id"].startswith("urn:uuid:"),
              "missing synthetic browser host identity")
        check(query["code_challenge_method"] == "S256" and len(query["code_challenge"]) == 43,
              "browser used an unexpected PKCE challenge")
        check(len(query["state"]) >= 32 and len(query["nonce"]) >= 32, "missing state or nonce")
        self.credentials.update((query["state"], query["nonce"]))
        redirect = urlsplit(query["redirect_uri"])
        check(redirect.scheme == "http" and redirect.netloc == f"127.0.0.1:{redirect.port}"
              and redirect.port and redirect.path == "/auth/callback" and not redirect.query,
              "browser did not use Hach's loopback redirect")
        self.consent = Consent(query["redirect_uri"], query["state"], query["nonce"],
                               query["code_challenge"], self.credential("consent"))
        return {"consent": self.consent.ticket}

    def approve(self, form):
        pending = self.consent
        check(pending is not None and form["consent"] == pending.ticket,
              "unexpected simulated browser consent")
        self.consent = None
        self.consent_count += 1
        code = self.credential("authorization-code")
        self.authorization = (code, pending)
        return pending.redirect + "?" + urlencode({
            "code": code, "state": pending.state, "iss": ISSUER, "client_id": CLIENT,
        })

    def tokens(self, form):
        check(form["client_id"] == CLIENT and form["resource"] == RESOURCE,
              "token exchange used a different client or resource")
        nonce = None
        if form["grant_type"] == "authorization_code":
            check(self.authorization is not None, "authorization code was reused")
            code, pending = self.authorization
            self.authorization = None
            check(form["code"] == code and form["redirect_uri"] == pending.redirect,
                  "token exchange did not match the approved browser callback")
            check(b64(hashlib.sha256(form["code_verifier"].encode()).digest()) == pending.challenge,
                  "token exchange PKCE verifier did not match consent")
            self.credentials.add(form["code_verifier"])
            self.registered = True
            nonce = pending.nonce
        else:
            check(form["grant_type"] == "refresh_token" and self.refresh is not None
                  and form["refresh_token"] == self.refresh, "unexpected refresh grant")
            self.refresh_count += 1
            if self.reject_refresh:
                self.refresh = None
                return 400, {"error": "invalid_grant", "error_description": self.error_canary}
        now = int(time.time())
        claims = {"iss": ISSUER, "aud": CLIENT, "sub": SUBJECT, "iat": now, "exp": now + 120}
        if nonce is not None:
            claims["nonce"] = nonce
        header = {"alg": "RS256", "kid": "fixture"}
        signed = ".".join(b64(json.dumps(part).encode()) for part in (header, claims))
        signature = openssl("dgst", "-sha256", "-sign", self.key, data=signed.encode())
        token = f"{signed}.{b64(signature)}"
        self.credentials.add(token)
        self.access, self.refresh = self.credential("access"), self.credential("refresh")
        self.issued = time.monotonic()
        return 200, {"access_token": self.access, "refresh_token": self.refresh,
                     "token_type": "Bearer", "expires_in": self.lifetime,
                     "scope": self.scope, "id_token": token}

    def plan_authorization(self, authorization):
        check(self.access is not None and authorization == f"Bearer {self.access}",
              "plan request omitted the current plan access token or used a billed key")

    def models(self):
        self.catalog_count += 1
        return {"models": [
            {"visibility": "list"},
            {"slug": MODEL, "display_name": "Fixture plan coder", "visibility": "list"},
            {"slug": "a-second-plan-model", "display_name": "Second", "visibility": "list"},
            {"slug": "fixture-hidden", "display_name": "Hidden", "visibility": "hide"},
        ]}

    def respond(self, request):
        check(bool(self.replies), "unexpected Responses request or retry")
        check(request.get("model") == MODEL, "Responses used a model outside the selected plan")
        check(request.get("stream") is True and request.get("store") is False,
              "Responses did not request an unstored stream")
        check(not self.has_credential(json.dumps(request).encode()),
              "a fixture credential escaped into the Responses body")
        reply = self.replies.popleft()
        return reply(request)


RESET_SOCKET = object()


@dataclass
class CutBody:
    status: int
    prefix: bytes
    length: int | None = None
    chunked: bool = False


class PlanServer(ThreadingHTTPServer):
    def get_request(self):
        conn, addr = super().get_request()
        if self.plan.reset_handshake.is_set():
            self.plan.reset_handshake.clear()
            try:
                conn.settimeout(5)
                check(conn.recv(1) == b"\x16", "expected a TLS handshake record")
                conn.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
            finally:
                conn.close()
            raise ConnectionResetError("fixture reset the handshake")
        return self.context.wrap_socket(conn, server_side=True), addr


class Endpoint(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def do_GET(self):
        self.dispatch()

    def do_POST(self):
        self.dispatch()

    def dispatch(self):
        try:
            self.route()
        except (AssertionError, KeyError, ValueError, TypeError) as error:
            detail = str(error) if isinstance(error, AssertionError) else type(error).__name__
            self.server.plan.failures.append(detail)
            self.payload(500, {"error": "fixture request rejected"})

    def route(self):
        plan = self.server.plan
        url = urlsplit(self.path)
        host = self.headers.get("Host", "").removesuffix(":443")
        method, path = self.command, url.path
        if host == BILLED and getattr(plan, "router_reply", None) is not None:
            if (method, path) == ("GET", "/api/v1/models"):
                self.payload(200, {"data": [{"id": "fixture-router"}]})
                return
            check((method, path) == ("POST", "/api/v1/chat/completions"), "unexpected OpenRouter route")
            check(self.headers.get("Authorization") == f"Bearer {plan.router_key}", "wrong saved bearer")
            check(not plan.has_credential(self.body()), "credential escaped into OpenRouter request body")
            self.payload(200, {"choices": [{"message": {"role": "assistant", "content": plan.router_reply},
                                            "finish_reason": "stop"}]})
            plan.router_reply = None
            return
        check(host in (AUTH, API), "request reached a billed or unexpected host")
        if host == AUTH:
            check(self.headers.get("Authorization") is None, "plan bearer leaked to sign-in host")
            if (method, path) == ("GET", "/.well-known/openid-configuration"):
                self.payload(200, {"issuer": ISSUER, "jwks_uri": f"{ISSUER}/fixture/jwks"})
                return
            if (method, path) == ("GET", "/fixture/jwks"):
                self.payload(200, {"keys": [plan.jwk]})
                return
            if (method, path) == ("GET", "/api/accounts/authorize"):
                self.payload(200, plan.consent_page(self.fields(url.query)))
                return
            if (method, path) == ("POST", "/fixture/consent"):
                self.payload(302, {}, location=plan.approve(self.fields(self.body().decode())))
                return
            if (method, path) == ("POST", "/api/accounts/oauth/token"):
                self.payload(*plan.tokens(self.fields(self.body().decode())))
                return
        if host == API:
            plan.plan_authorization(self.headers.get("Authorization"))
            if (method, path) == ("GET", "/v1/models"):
                self.payload(200, plan.models())
                return
            if (method, path) == ("POST", "/v1/responses"):
                reply = plan.respond(json.loads(self.body()))
                if reply is None:  # Close the HTTP/1.0 connection without sending headers.
                    return
                if reply is RESET_SOCKET:
                    self.connection.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
                    self.close_connection = True
                    return
                if isinstance(reply, CutBody):
                    self.protocol_version = "HTTP/1.1"
                    self.send_response(reply.status)
                    self.send_header("Connection", "close")
                    if reply.chunked:
                        self.send_header("Transfer-Encoding", "chunked")
                    self.send_header("Content-Type", "text/event-stream" if reply.status == 200 else "application/json")
                    if reply.length is not None:
                        self.send_header("Content-Length", str(reply.length))
                    self.end_headers()
                    self.wfile.write(reply.prefix)
                    return
                status, response = reply
                self.payload(status, response, stream=status == 200)
                return
        check(False, "request reached a billed or unexpected endpoint")

    def body(self):
        return self.rfile.read(int(self.headers["Content-Length"]))

    @staticmethod
    def fields(query):
        values = parse_qs(query, strict_parsing=True)
        check(all(len(items) == 1 for items in values.values()), "duplicate OAuth field")
        return {key: items[0] for key, items in values.items()}

    def payload(self, status, value, *, stream=False, location=None):
        data = json.dumps(value).encode()
        if stream:
            data = b"event: response.completed\ndata: " + data + b"\n\n"
        self.send_response(status)
        self.send_header("Content-Type", "text/event-stream" if stream else "application/json")
        self.send_header("Content-Length", str(len(data)))
        if location:
            self.send_header("Location", location)
        self.end_headers()
        self.wfile.write(data)


def completed(*items):
    return 200, {"type": "response.completed", "response": {
        "status": "completed", "output": items,
        "usage": {"input_tokens": 8, "output_tokens": 3, "total_tokens": 11},
    }}


def answer(text):
    return completed({"type": "message", "role": "assistant",
                      "content": [{"type": "output_text", "text": text}]})


def tool(request, call_id, name, **args):
    offered = {entry["name"] for namespace in request.get("tools", [])
               if namespace["type"] == "namespace" and namespace["name"] == "hach"
               for entry in namespace["tools"] if entry["type"] == "function"}
    check(name in offered, f"CLI did not offer {name} to the plan")
    return completed({"type": "function_call", "id": f"fc_{call_id}", "call_id": call_id,
                      "namespace": "hach", "name": name, "arguments": json.dumps(args)})


def result_for(request, call_id):
    matches = [item["output"] for item in request["input"]
               if item.get("type") == "function_call_output" and item.get("call_id") == call_id]
    check(len(matches) == 1, f"missing or duplicated tool result for {call_id}")
    return matches[0]


def exercise(plan, workspace, bin_dir):
    env = {
        "HOME": str(HOME), "PATH": f"{bin_dir}:/usr/bin:/bin", "LANG": "C.UTF-8",
        "GHCRTS": "-N2", "SSL_CERT_FILE": str(CA), "SYSTEM_CERTIFICATE_PATH": str(CA),
        "HACH_PROVIDER": "openrouter", "OPENROUTER_MODEL": "fixture-billed-router",
        "OPENAI_MODEL": "fixture-billed-openai", "OPENAI_BASE_URL": RESOURCE,
        "OPENROUTER_API_KEY": plan.billed["openrouter"], "OPENAI_API_KEY": plan.billed["openai"],
        "HACH_GOAL_TRUST": json.dumps({str(workspace.resolve()): True}),
        "CLAUDE_CODE_GOAL_PROVIDER": "openrouter",
        "ANTHROPIC_DEFAULT_HAIKU_MODEL": "fixture-billed-evaluator",
        "CLAUDE_CODE_GOAL_REASONING_EFFORT": "high",
    }
    hach = ["hach"]
    print_json = ["-p", "--output-format", "json", "--max-turns", "5",
                  "--permission-mode", "acceptEdits"]
    chatgpt_args = ["--provider", "chatgpt", "--model", MODEL]

    def clean(data, label):
        check(not plan.has_credential(data),
              f"{label}: a fixture credential escaped the credential backend")

    def run(label, *args, exit_code=0, replies=()):
        plan.replies.extend(replies)
        process = subprocess.run(args, cwd=workspace, env=env, user=UID, group=GID,
                                 extra_groups=(), stdin=subprocess.DEVNULL, capture_output=True,
                                 timeout=35)
        clean(process.stdout + process.stderr, label)
        stdout = process.stdout.decode().strip()
        stderr = process.stderr.decode().strip()
        diagnostic = (stderr or stdout)[-400:]
        check(not plan.failures, f"{label}: {'; '.join(plan.failures)}")
        check(not plan.replies,
              f"{label}: missing {len(plan.replies)} Responses request(s). {diagnostic}")
        expected_codes = exit_code if isinstance(exit_code, tuple) else (exit_code,)
        check(process.returncode in expected_codes,
              f"{label}: exit {process.returncode}, expected {exit_code}. {diagnostic}")
        return stdout, stderr

    def output(label, args, *, expected=None, error=None, replies=()):
        stdout, _ = run(label, *hach, *args, exit_code=int(error is not None), replies=replies)
        try:
            value = json.loads(stdout)
        except ValueError:
            raise AssertionError(f"{label}: CLI did not return JSON") from None
        if error:
            check(error.casefold() in value.get("error", "").casefold(),
                  f"{label}: missing expected diagnostic {error!r}")
        else:
            check(all(value.get(key) == val for key, val in expected.items()),
                  f"{label}: unexpected CLI result")
        print(f"PASS {label}", flush=True)

    entry, _ = run("staged CLI", "sh", "-c", "command -v hach && hach --version")
    resolved, version = entry.splitlines()
    digest = hashlib.sha256(Path(resolved).read_bytes()).hexdigest()
    check(Path(resolved) == bin_dir / "hach" and
          digest == hashlib.sha256(Path("/input/hach").read_bytes()).hexdigest(),
          "the CLI on PATH differs from the staged Linux binary")
    print(f"{version} on {platform.system()}/{platform.machine()} at {resolved}, SHA-256 {digest}")

    def check_opener_reaped():
        pid = int(OPENER_PID.read_text())
        check(not Path(f"/proc/{pid}").exists(), "Hach left its browser opener behind")
        OPENER_PID.unlink()

    def demo(provider, key=None):
        # A new tmux server per project prevents reuse of environment or terminal state.
        project = HOME / f"{provider}-second-project"
        project.mkdir()
        os.chown(project, UID, GID)
        socket_name = f"auth-{provider}"
        base = ["tmux", "-L", socket_name, "-f", "/dev/null"]
        shell_env = {k: v for k, v in env.items() if k not in ("OPENROUTER_API_KEY", "OPENAI_API_KEY")}
        shell_env.update(PS1="demo$ ", HISTFILE="/dev/null", TERM="xterm", ENV="/dev/null")
        frames = []
        recording = os.getenv("HACH_DEMO_FRAMES")
        start = time.monotonic()

        def mux(*args, data=None):
            return subprocess.run([*base, *args], input=data, cwd=directory, env=shell_env,
                                  user=UID, group=GID, extra_groups=(), check=True,
                                  capture_output=True, timeout=10).stdout

        def wait_for(marker):
            deadline = time.monotonic() + 20
            while time.monotonic() < deadline:
                pane = mux("capture-pane", "-p").decode().rstrip()
                clean(pane.encode(), "auth demo pane")
                if recording and pane and (not frames or frames[-1][1] != pane):
                    frames.append((round(time.monotonic() - start, 3), pane))
                if marker in pane:
                    if recording:
                        time.sleep(1)
                    return
                time.sleep(.1)
            raise AssertionError(f"{provider} terminal did not show {marker!r}: {pane}")

        def command(text, expected):
            mux("send-keys", "-l", text)
            if recording:
                wait_for(text[-15:])
            mux("send-keys", "Enter")
            wait_for(expected)

        for first, directory in ((True, workspace), (False, project)):
            mux("new-session", "-d", "-x", "96", "-y", "20", "/bin/sh -i")
            try:
                wait_for("demo$")
                command('printf "project: %s; key env: %s\\n" "${PWD##*/}" "${OPENROUTER_API_KEY-unset}"',
                        f"project: {directory.name}; key env: unset")
                if first:
                    command(f"hach auth login {provider}", "(hidden):" if key else "Connected.")
                    if key:
                        mux("load-buffer", "-", data=key.encode())
                        mux("paste-buffer", "-d")
                        mux("send-keys", "Enter")
                        wait_for("Saved OpenRouter key")
                receipt = f"Authenticated in {directory.name}."
                if key:
                    plan.router_reply = receipt
                else:
                    plan.replies.append(lambda _: answer(receipt))
                model = "fixture-router" if key else MODEL
                command(f"hach -p --provider {provider} --model {model} 'Where am I signed in?'", receipt)
            finally:
                mux("kill-server")
        check(not plan.replies and plan.router_reply is None, "demo did not reach provider")
        if recording:
            print("TMUX_FRAMES " + json.dumps([provider, frames]), flush=True)
        print(f"PASS {provider} login once, two tmux servers and projects, no key env", flush=True)

    plan.router_reply = None
    router_key = plan.credential("saved-router")
    plan.router_key = router_key
    demo("openrouter", router_key)
    router_record = AUTH_DIR / ".hach-openrouter-key"
    legacy_router = HOME / router_record.name
    for directory in (AUTH_DIR.parent, AUTH_DIR):
        check(directory.stat().st_mode & 0o777 == 0o700, f"{directory} is not private")
    check(not legacy_router.exists(), "login wrote a legacy key")
    check(router_record.stat().st_mode & 0o777 == 0o600, "OpenRouter key is not private")
    saved_record = router_record.read_bytes()
    no_key = ["env", "-u", "OPENROUTER_API_KEY", "hach", "-p", "--model", "fixture-router"]
    def reject(label, args, fragment):
        stdout, stderr = run(label, *args, exit_code=1)
        check(fragment in stdout + stderr, f"{label}: wrong diagnostic")

    def refused_login(label, entered, environment, expected):
        master, slave = pty.openpty()
        try:
            with subprocess.Popen(["hach", "auth", "login", "openrouter"], stdin=slave, stdout=slave,
                                  stderr=slave, cwd=workspace, env=environment, user=UID, group=GID,
                                  extra_groups=()) as child:
                try:
                    transcript = b""
                    while b"(hidden):" not in transcript:
                        check(select.select([master], [], [], 5)[0], f"{label}: prompt timeout")
                        transcript += os.read(master, 4096)
                    check(not termios.tcgetattr(slave)[3] & termios.ECHO, f"{label}: key echoed")
                    os.write(master, entered + b"\n")
                    check(child.wait(timeout=5) == 1, f"{label}: accepted invalid login")
                    while select.select([master], [], [], 0)[0]:
                        transcript += os.read(master, 4096)
                    clean(transcript, label)
                    check(expected in transcript, f"{label}: wrong diagnostic")
                    check(termios.tcgetattr(slave)[3] & termios.ECHO, f"{label}: echo not restored")
                finally:
                    child.kill()
        finally:
            os.close(master)
            os.close(slave)

    for entry in (b"", b"invalid " + router_key.encode()):
        refused_login("invalid key", entry, env, b"Expected a nonempty OpenRouter key")
    redirected = workspace / "redirected-home"
    redirected_auth = redirected / ".hach" / "auth"
    run("create redirected home", "mkdir", "-m", "700", redirected)
    replacement_key = plan.credential("refused-router").encode()
    refused_login("redirected HOME", replacement_key, dict(env, HOME=str(redirected)),
                  b"private Hach credential")
    check(not (redirected_auth / router_record.name).exists()
          and not (redirected / router_record.name).exists(), "login wrote a redirected key")
    check(router_record.read_bytes() == saved_record, "a failed login replaced the saved key")
    plan.router_reply = "Default model accepted."
    stdout, _ = run("saved key without model", "env", "-u", "OPENROUTER_API_KEY", "-u", "OPENROUTER_MODEL", "hach", "-p", "hello")
    check("Default model accepted." in stdout, "saved login did not start without a model")
    for directory in (AUTH_DIR.parent, AUTH_DIR):
        marker = directory / ".git"
        run("stage nested checkout", "mkdir", marker)
        try:
            refused_login("nested checkout login", replacement_key, env, b"private Hach credential")
            check(router_record.read_bytes() == saved_record, "login replaced a key in a checkout")
        finally:
            marker.rmdir()
    run("create redirected auth directories", "install", "-d", "-m", "700", redirected_auth.parent,
        redirected_auth)
    for directory in (redirected_auth, redirected):
        run("stage redirected fixture key", "cp", "-p", router_record, directory)
    reject("redirected HOME lookup", ["env", f"HOME={redirected}", *no_key, "hello"],
           "OPENROUTER_API_KEY is missing")
    reject("redirected HOME sign-out", ["env", f"HOME={redirected}", *hach, "auth", "logout", "openrouter"],
           "private Hach credential")
    check(router_record.read_bytes() == saved_record and (redirected_auth / router_record.name).is_file(),
          "sign-out with redirected HOME touched credentials")
    shutil.rmtree(redirected)
    reject("noninteractive login", ["hach", "auth", "login", "openrouter"], "interactive terminal")
    reject("custom endpoint", no_key + ["--base-url", RESOURCE, "hello"], "OPENROUTER_API_KEY is missing")
    run("stage legacy key", "cp", "-p", router_record, legacy_router)
    directory_backup = AUTH_DIR.with_name("fixture-auth")
    AUTH_DIR.rename(directory_backup)
    AUTH_DIR.symlink_to(directory_backup, target_is_directory=True)
    reject("symlink auth directory", no_key + ["hello"], "private Hach credential")
    refused_login("save through symlink auth directory", replacement_key, env,
                  b"private Hach credential")
    AUTH_DIR.unlink()
    directory_backup.rename(AUTH_DIR)
    check(router_record.read_bytes() == saved_record, "login replaced the key through a symlink")
    run("set auth_dir mode as owner", "chmod", "755", AUTH_DIR)
    reject("public auth directory", no_key + ["hello"], "private Hach credential")
    run("set auth_dir mode as owner", "chmod", "700", AUTH_DIR)
    run("change key permissions as owner", "chmod", "644", str(router_record))
    reject("public credential file", no_key + ["hello"], "private Hach credential")
    router_record.unlink()
    router_record.symlink_to(OPENER_PID)
    reject("symlink credential", no_key + ["hello"], "private Hach credential")
    router_record.unlink()
    os.mkfifo(router_record)
    reject("FIFO credential", no_key + ["hello"], "private Hach credential")
    router_record.unlink()
    run("set legacy_router mode as owner", "chmod", "644", legacy_router)
    reject("public legacy credential", no_key + ["hello"], "private Hach credential")
    run("set legacy_router mode as owner", "chmod", "600", legacy_router)
    AUTH_DIR.rename(directory_backup)
    plan.router_reply = "Legacy key accepted."
    stdout, _ = run("read legacy key", *no_key, "hello")
    check("Legacy key accepted." in stdout and plan.router_reply is None, "legacy key was not used")
    check(legacy_router.read_bytes() == saved_record and not AUTH_DIR.exists(),
          "reading the legacy key modified credential storage")
    directory_backup.rename(AUTH_DIR)
    run("stage current OpenRouter key alongside legacy", "cp", "-p", legacy_router, router_record)
    run("sign out OpenRouter", *hach, "auth", "logout", "openrouter")
    check(not router_record.exists() and not legacy_router.exists(), "OpenRouter sign-out left credentials")
    reject("inference after OpenRouter sign-out", no_key + ["hello"], "OPENROUTER_API_KEY is missing")
    run("repeat OpenRouter sign-out", *hach, "auth", "logout", "openrouter")
    print("PASS OpenRouter sign-out removes saved and legacy keys", flush=True)
    print("PASS blank, whitespace, redirected HOME, hidden input, echo restoration, FIFO")
    print("PASS noninteractive, custom endpoint, public file and symlink rejected", flush=True)

    run("cancelled browser sign-in", "env", "HACH_FIXTURE_CANCEL_LOGIN=1", *hach, *LOGIN,
        exit_code=(-signal.SIGINT, 128 + signal.SIGINT))
    check_opener_reaped()
    demo("chatgpt")
    check_opener_reaped()
    check(plan.consent_count == 1, "sign-in did not finish")
    catalog, _ = run("model discovery", *hach, *MODELS)
    check(catalog.splitlines() == [MODEL, "a-second-plan-model"], "CLI did not list the offered plan model")
    print("PASS browser sign-in and model discovery", flush=True)
    output("model selection rejects an unlisted model", [
        "--provider", "chatgpt", "--model", "fixture-hidden", *print_json, "Say hello.",
    ], error="model not available")

    config = HOME / ".config/hach/settings.json"
    config.parent.mkdir(parents=True, exist_ok=True)
    config.write_text(json.dumps({"llm_provider": "chatgpt"}))
    legacy = HOME / ".claude/settings.json"
    legacy.parent.mkdir(exist_ok=True)
    legacy.write_text("{")
    provider = env.pop("HACH_PROVIDER")
    key = env.pop("OPENROUTER_API_KEY")
    tmux = ["tmux", "-L", "hach-fish", "-f", "/dev/null"]
    run("start bare hach in Fish", *tmux, "new-session", "-d", "-x", "140", "-y", "32", "fish", "-c", "hach")
    try:
        deadline = time.monotonic() + 15
        while True:
            pane, _ = run("capture Hach prompt", *tmux, "capture-pane", "-p")
            if all(marker in pane for marker in ("Prompt (Active)", MODEL, "Using ChatGPT plan")):
                break
            check(time.monotonic() < deadline, "bare hach in Fish did not reach the configured ChatGPT prompt")
            time.sleep(0.1)
        print("PASS bare hach in Fish reaches the user-configured ChatGPT prompt", flush=True)
    finally:
        run("close Fish smoke session", *tmux, "kill-server")
    output("user settings select ChatGPT without flags or an OpenRouter key", [*print_json, "Say hello."],
           expected={"answer": "Hello."}, replies=(lambda _: answer("Hello."),))
    managed = Path("/etc/hach/managed-settings.json")
    managed.write_text('{"disableAllHooks":true}')
    output("system policy blocks goals in an approved workspace", [*print_json, "/goal Say hello."],
           error="hooks are restricted")
    managed.unlink()
    env.update(HACH_PROVIDER=provider, OPENROUTER_API_KEY=key)
    config.unlink()

    path = f"notes-{secrets.token_hex(6)}.txt"
    contents = f"fixture file contents {secrets.token_hex(24)}"
    (workspace / path).write_text(contents)
    read_prompt = f"Read {path}."
    follow_prompt = "Recall what you read, then try to write the marker."
    read_ack, deny_ack, goal_ack = "Read receipt recorded.", "Write denied.", "Goal receipt given."

    reasoning = {"type": "reasoning", "id": "rs_read", "summary": [],
                 "encrypted_content": secrets.token_hex(32)}

    def read_request(request):
        check(any(item.get("role") == "user" and item.get("content") == read_prompt
                  for item in request["input"]), "read prompt did not reach Responses")
        check(contents not in json.dumps(request), "random contents leaked before the read")
        check("reasoning.encrypted_content" in request.get("include", []),
              "stateless tool round did not request its encrypted reasoning")
        status, event = tool(request, "call_read", "read_file", path=path)
        event["response"]["output"] = [reasoning, *event["response"]["output"]]
        return status, event

    def read_result(request):
        check(reasoning in request["input"], "tool round lost its encrypted reasoning")
        check(result_for(request, "call_read") == contents,
              "upstream did not receive the contents read by Hach")
        return answer(read_ack)

    def follow_up(request):
        turns = {(item["role"], item.get("content")) for item in request["input"] if "role" in item}
        check({("assistant", read_ack), ("user", follow_prompt)} <= turns,
              "continued session lost its prior answer or follow-up prompt")
        return tool(request, "call_deny", "write_file", path="denied.txt", content="unexpected")

    def denied(request):
        check("denied by permission rule" in result_for(request, "call_deny").casefold(),
              "upstream did not receive Hach's permission denial")
        check(not (workspace / "denied.txt").exists(), "denied tool changed the workspace")
        return answer(deny_ack)

    def goal_agent(request):
        check("max_output_tokens" not in request, "goal agent received the evaluator's cap")
        return answer(goal_ack)

    def evaluate(request):
        check(request.get("max_output_tokens") == 512,
              "goal evaluator did not send max_output_tokens=512")
        check(not request.get("tools") and "tool_choice" not in request,
              "goal evaluator exposed tools")
        check(request.get("reasoning", {}).get("effort") == "high",
              "goal evaluator did not apply reasoning effort")
        check(any(item.get("role") == "user" and goal_ack in item.get("content", "")
                  for item in request["input"]), "goal evaluator did not receive transcript evidence")
        return answer(json.dumps({"ok": True, "reason": goal_ack}))

    def tui_turn(replies, expected):
        plan.replies.extend(replies)
        tui = dict(cwd=workspace, env=env, user=UID, group=GID, extra_groups=(),
                   capture_output=True, check=True, timeout=15)
        subprocess.run([*tmux, "new-session", "-d", "-x", "140", "-y", "40",
                        *hach, *chatgpt_args, "--extended", read_prompt], **tui)
        try:
            deadline = time.monotonic() + 20
            while True:
                pane = subprocess.run([*tmux, "capture-pane", "-p"], **tui).stdout
                clean(pane, "retry transcript")
                check(not plan.failures, "; ".join(plan.failures))
                if expected in pane and not plan.replies:
                    return pane
                check(b"Could not complete the connection to ChatGPT." not in pane,
                      "TUI stopped: Could not complete the connection to ChatGPT.")
                check(time.monotonic() < deadline, "TUI did not render the expected result")
                time.sleep(0.1)
        finally:
            subprocess.run([*tmux, "kill-server"], **tui)

    delta = b'data: {"type":"response.output_text.delta","delta":"unfinished"}\n\n'
    drops = [None, RESET_SOCKET, CutBody(200, delta), CutBody(200, delta, len(delta) + 100),
             CutBody(200, b"100\r\n" + delta, chunked=True)]
    for drop in drops:
        interrupted = []

        def drop_after_read(request):
            read_result(request)
            interrupted.append(request)
            return drop

        def resume_after_read(request):
            check(interrupted == [request], "retry changed the pending Responses request")
            return answer("Recovered after reading.")

        pane = tui_turn([read_request, drop_after_read, resume_after_read], b"Recovered after reading.")
        check(b"retrying in 1s (1/3)" in pane, "missing retry notice")
    check((workspace / "tool-runs").read_text().splitlines() == ["run"] * len(drops),
          "retry ran a completed tool again")
    print("PASS ChatGPT TUI retries the same tool result without a user bump", flush=True)

    def read_before_reset(request):
        reply = read_request(request)
        plan.reset_handshake.set()
        return reply

    pane = tui_turn([read_before_reset, read_result], read_ack.encode())
    check(b"retrying in 1s (1/3)" in pane, "TLS reset bypassed interactive retry")
    check((workspace / "tool-runs").read_text().splitlines() == ["run"] * (len(drops) + 1),
          "TLS reset replayed a completed tool")
    print("PASS ChatGPT TUI recovers from a TLS handshake reset without a user bump", flush=True)

    pane = tui_turn([lambda _: (400, {"error": {"message": plan.error_canary}})], b"ChatGPT (HTTP 400)")
    check(b"retrying" not in pane and plan.error_canary.encode() not in pane, "retried or exposed a 400")

    pane = tui_turn([lambda _: CutBody(401, b'{', 500)], b"ChatGPT (HTTP 401)")
    check(b"Connection interrupted; retrying" not in pane, "retried after an HTTP rejection")

    for recover in (True, False):
        attempts = []

        def record(request):
            attempts.append((time.monotonic(), request))
            return answer("Recovered on retry three.") if recover and len(attempts) == 4 else None

        expected = (b"Recovered on retry three." if recover else
                    b"Could not complete the connection to ChatGPT.")
        pane = tui_turn([record] * 4, expected)
        check(len(attempts) == 4, f"expected four attempts, saw {len(attempts)}")
        check(all(request == attempts[0][1] for _, request in attempts),
              "backoff changed the pending Responses request")
        gaps = [b[0] - a[0] for a, b in zip(attempts, attempts[1:])]
        for index, (gap, seconds) in enumerate(zip(gaps, (1, 2, 4)), start=1):
            check(gap >= seconds - 0.1, f"retry {index} arrived too early: {gap:.3f}s")
            check(f"retrying in {seconds}s ({index}/3)".encode() in pane,
                  f"missing notice for retry {index}")
        result = "recovers" if recover else "stops"
        print(f"PASS ChatGPT TUI {result} after three retries; gaps "
              + ", ".join(f"{gap:.2f}s" for gap in gaps), flush=True)
        if not recover:
            print(pane.decode().rstrip(), flush=True)
    output("headless disconnect is not retried", [*chatgpt_args, *print_json, read_prompt],
           error="Could not complete the connection", replies=(lambda _: None,))

    output("read tool and correlated result", [*chatgpt_args, *print_json, "--extended", read_prompt],
           expected={"answer": read_ack}, replies=(read_request, read_result))
    output("rejected model override preserves the saved selection", [
        "--continue", "--model", "fixture-hidden", *print_json, "Say hello.",
    ], error="model not available")
    output("follow-up and denied write", ["--continue", *print_json, "--extended", follow_prompt],
           expected={"answer": deny_ack}, replies=(follow_up, denied))
    output("goal evaluator uses plan with billed overrides", [
        "--continue", *print_json, "/goal Return the final receipt.",
    ], expected={"answer": goal_ack, "goal_status": "achieved"},
           replies=(goal_agent, evaluate))

    for label, status, code, message in [
        ("Responses quota", 429, "subscription_sharing_usage_limit_exceeded", "sharing quota"),
        ("Responses scope", 403, "chatpass_v2_scope_not_authorized", "lacks permission"),
        ("Responses unauthorized", 401, "invalid_token", "sign in"),
    ]:
        def fail(_):
            return status, {"error": {"code": code, "message": plan.error_canary}}

        output(label, [*chatgpt_args, *print_json, "Report the plan error."],
               error=message, replies=(fail,))

    plan.lifetime = 1
    run("short-lived sign-in", *hach, *LOGIN)
    legacy_chatgpt = HOME / RECORD.name
    check(not legacy_chatgpt.exists(), "sign-in wrote a legacy ChatGPT session")
    RECORD.rename(legacy_chatgpt)
    legacy_bytes = legacy_chatgpt.read_bytes()
    time.sleep(max(0, plan.issued + 1.2 - time.monotonic()))
    plan.lifetime = 3600
    old_access = plan.access
    before = plan.refresh_count
    for _ in range(2):
        catalog, _ = run("models after expired access", *hach, *MODELS)
        check(catalog.splitlines() == [MODEL, "a-second-plan-model"], "rotated credentials could not list models")
    check(plan.access != old_access and plan.refresh_count == before + 1,
          "CLI did not reuse the credential rotated after expiry")
    check(RECORD.is_file() and legacy_chatgpt.read_bytes() == legacy_bytes,
          "refresh failed to preserve the legacy session and save its replacement under auth")
    legacy_chatgpt.unlink()
    print("PASS expired legacy session refreshes once and persists rotation under auth", flush=True)

    plan.lifetime = 1
    run("sign-in before invalid refresh", *hach, *LOGIN)
    time.sleep(max(0, plan.issued + 1.2 - time.monotonic()))
    plan.reject_refresh = True
    before, catalogs = plan.refresh_count, plan.catalog_count
    for _ in range(2):
        _, diagnostic = run("expired refresh rejected", *hach, *MODELS, exit_code=1)
        check("sign in" in diagnostic.casefold(), "refresh rejection omitted sign-in guidance")
    check(plan.refresh_count == before + 1 and plan.catalog_count == catalogs,
          "CLI retried an invalidated grant or reached models without a usable token")
    print("PASS expired refresh requires sign-in", flush=True)

    plan.lifetime = 3600
    plan.scope = SCOPES.removesuffix(" chatgpt.tokens.use.direct")
    _, diagnostic = run("missing scope grant", *hach, *LOGIN, exit_code=1)
    check("permissions" in diagnostic.casefold(), "token scope rejection omitted guidance")
    _, diagnostic = run("models after rejected scope", *hach, *MODELS, exit_code=1)
    check("sign in" in diagnostic.casefold() and plan.catalog_count == catalogs,
          "CLI used a token grant with missing scope")
    print("PASS sign-in rejects a token grant with missing scope", flush=True)

    for root in (HOME, workspace):
        for file in root.rglob("*"):
            if file != RECORD and file.is_file() and not file.is_symlink():
                clean(file.read_bytes(), "Hach home or workspace")
    check(RECORD.is_file() and RECORD.stat().st_mode & 0o077 == 0,
          "fixture credential store was not private")
    print("PASS no billed requests or fixture credential leaks", flush=True)

    plan.scope = SCOPES
    plan.reject_refresh = False
    run("sign in before ChatGPT sign-out", *hach, *LOGIN)
    run("stage a legacy ChatGPT sign-in", "cp", "-p", RECORD, legacy_chatgpt)
    run("sign out ChatGPT", *hach, "auth", "logout", "chatgpt")
    check(not RECORD.exists() and not legacy_chatgpt.exists(), "ChatGPT sign-out left credentials")
    _, diagnostic = run("models after ChatGPT sign-out", *hach, *MODELS, exit_code=1)
    check("sign in" in diagnostic.casefold(), "ChatGPT sign-out omitted sign-in guidance")
    run("repeat ChatGPT sign-out", *hach, "auth", "logout", "chatgpt")
    print("PASS ChatGPT sign-out removes saved and legacy sessions", flush=True)


def numeric_uid_turn(root, binary):
    uid = 32123
    try:
        pwd.getpwuid(uid)
    except KeyError:
        pass
    else:
        raise AssertionError("numeric fixture UID has an account entry")
    home = root / "numeric-home"
    home.mkdir(mode=0o700)
    os.chown(home, uid, uid)
    workspace = root / "numeric-workspace"
    workspace.mkdir()
    (workspace / ".env").write_text("OPENAI_MODEL=fixture-numeric\n")

    class Reply(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_POST(self):
            request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            check(request["model"] == "fixture-numeric", "did not load workspace .env")
            body = json.dumps({"choices": [{"message": {"role": "assistant", "content": "ok"},
                                            "finish_reason": "stop"}]}).encode()
            self.send_response(200)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

    with ThreadingHTTPServer(("127.0.0.1", 0), Reply) as server:
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            result = subprocess.run([binary, "--print", "--provider", "openai-compatible",
                                     "--base-url", f"http://127.0.0.1:{server.server_port}/v1", "hello"],
                                    user=uid, group=uid, extra_groups=(), env={"HOME": str(home),
                                    "PATH": os.defpath}, cwd=workspace, capture_output=True, timeout=20)
            check(result.returncode == 0 and result.stdout.strip() == b"ok",
                  "ordinary workspace read failed for a UID without an account entry")
        finally:
            server.shutdown()
            thread.join()
    print("PASS workspace .env and inference without a passwd entry", flush=True)


def main():
    check(platform.system() == "Linux" and os.geteuid() == 0 and Path("/input/hach").is_file(),
          "use scripts/test-chatgpt-plan.sh with a staged Linux hach")
    check({entry.name for entry in Path("/sys/class/net").iterdir()} == {"lo"},
          "fixture container has a non-loopback network interface")
    for host in (AUTH, API, BILLED):
        addresses = {info[4][0] for info in socket.getaddrinfo(host, 443, type=socket.SOCK_STREAM)}
        check(addresses == {"127.0.0.1"}, "fixture hostname is not loopback-only")

    with tempfile.TemporaryDirectory(prefix="hach-plan-") as directory:
        root = Path(directory)
        root.chmod(0o711)
        bin_dir = root / "bin"
        bin_dir.mkdir()
        binary = bin_dir / "hach"
        shutil.copyfile("/input/hach", binary)
        binary.chmod(0o755)
        numeric_uid_turn(root, binary)
        workspace = root / "workspace"
        workspace.mkdir()
        settings = workspace / ".hach"
        settings.mkdir()
        (settings / "settings.json").write_text(json.dumps({
            "permission_rules": [{"action": "deny", "tool": "write_file"}],
            "hooks": {"post_tool_use": [{"handler": {"type": "command", "command": "echo run >> tool-runs"}}]},
        }))
        os.chown(workspace, UID, GID)
        plan = Plan(root)
        plan.reset_handshake = threading.Event()
        context = tls_context(root)
        with PlanServer(("127.0.0.1", 443), Endpoint) as server:
            server.plan = plan
            server.context = context
            thread = threading.Thread(target=server.serve_forever)
            thread.start()
            try:
                exercise(plan, workspace, bin_dir)
            finally:
                server.shutdown()
                thread.join()
    return 0


if __name__ == "__main__":
    try:
        name = Path(sys.argv[0]).name
        if name == "xdg-open":
            sys.exit(browser(sys.argv[1]))
        sys.exit(main())
    except (AssertionError, OSError, subprocess.SubprocessError) as error:
        print(f"ChatGPT plan fixture failed: {error}", file=sys.stderr)
        sys.exit(1)
