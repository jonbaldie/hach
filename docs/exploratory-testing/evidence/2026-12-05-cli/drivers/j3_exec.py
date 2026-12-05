#!/usr/bin/env python3
"""J3 driver: --exec / worktree / error recovery via public CLI + fixture. No secrets logged."""
import hashlib, http.server, json, os, shutil, signal, subprocess, threading, time
from pathlib import Path

SCRATCH = Path("/Users/jonathanbaldie/.fleet/events/scratch/9e2e75bc482aeeba1b7457a6c3c6310a3b27dd66175f05cd568410daee9d5cfd/et.QspHtx")
WORK = SCRATCH / "work" / "j3"
LOG = SCRATCH / "evidence" / "j3.jsonl"
BIN = Path("/Users/jonathanbaldie/.local/bin/hach")

def record(d):
    with LOG.open("a") as f:
        f.write(json.dumps(d, ensure_ascii=False) + "\n")

def run(label, args, cwd, timeout=120, env=None, hach=True):
    cmd = ([str(BIN)] if hach else []) + args
    t0 = time.monotonic()
    try:
        p = subprocess.run(cmd, cwd=cwd, env=env or ENV, input="", capture_output=True, text=True, errors="replace", timeout=timeout)
        d = dict(label=label, cwd=str(cwd), args=args, exit=p.returncode, stdout=p.stdout, stderr=p.stderr, elapsed=round(time.monotonic()-t0,2))
    except subprocess.TimeoutExpired as e:
        d = dict(label=label, cwd=str(cwd), args=args, timeout=timeout, stdout=str(e.stdout), stderr=str(e.stderr))
    record(d)
    print(d.get("label"), d.get("exit"), d.get("elapsed"), flush=True)
    return d

# isolated env
ENV = os.environ.copy()
for k in ("HACH_PROVIDER","OPENAI_BASE_URL","OPENAI_MODEL","OPENAI_API_KEY","OPENROUTER_MODEL","OPENROUTER_API_KEY"):
    ENV.pop(k, None)
ENV["GHCRTS"] = "-N2"
ENV["HOME"] = str(SCRATCH / "work" / "j3-home")
ENV["CLAUDE_CONFIG_DIR"] = str(SCRATCH / "work" / "j3-config")
(SCRATCH/"work"/"j3-config"/".claude").mkdir(parents=True, exist_ok=True)
(SCRATCH/"work"/"j3-config"/".claude"/"settings.json").write_text('{"effort_level":"high"}\n')

if WORK.exists():
    shutil.rmtree(WORK)
WORK.mkdir(parents=True)
record(dict(label="run-start", binary=str(BIN), sha256=hashlib.sha256(BIN.read_bytes()).hexdigest(), scratch=str(SCRATCH)))

# shell journey
ws = WORK / "repo space café"
ws.mkdir()
run("git-init", ["git","init","-q"], ws, hach=False)
(ws/"tracked.txt").write_text("original\n")
run("git-add", ["git","add","tracked.txt"], ws, hach=False)
run("git-commit", ["git","-c","user.name=Exploration","-c","user.email=exploration@example.invalid","commit","-qm","fixture"], ws, hach=False)
run("exec-streams", ["--exec","printf out; printf err >&2; exit 7"], ws)
run("init", ["--init"], ws)
before = (ws/"CLAUDE.md").read_bytes()
run("init-again", ["--init"], ws)
record(dict(label="init-preserved", unchanged=before==(ws/"CLAUDE.md").read_bytes()))
run("worktree-create", ["-w","explore","--exec","pwd; printf changed > tracked.txt; cat tracked.txt"], ws)
record(dict(label="worktree-root-file", content=(ws/"tracked.txt").read_text()))
run("worktree-reopen", ["-w","explore","--exec","pwd; cat tracked.txt; git status --short"], ws)
run("worktree-traversal", ["-w","../escape","-p","--output-format","json","hello"], ws)
run("worktree-list", ["git","worktree","list","--porcelain"], ws, hach=False)

# exec timeout validation (each must be fast, no hang)
for val in ["0","-1","abc","604801","1.5"]:
    run(f"exec-timeout-{val}", ["--exec-timeout", val, "--exec","echo hi"], ws)

# exec timeout kills process group: child sleeps, parent bash sleeps; verify no orphan after timeout
hb = ws / "heartbeat.txt"
if hb.exists(): hb.unlink()
t0=time.monotonic()
run("exec-timeout-kill", ["--exec-timeout","1","--exec","(touch heartbeat.txt; sleep 30) & wait"], ws)
el = time.monotonic()-t0
record(dict(label="exec-timeout-kill-elapsed", elapsed=round(el,2), heartbeat_exists=hb.exists()))
# check orphans: look for sleep 30 owned by this user spawned recently; just record ps
p = subprocess.run(["ps","-Ao","pid,command"], capture_output=True, text=True)
sleeps = [l for l in p.stdout.splitlines() if "sleep 30" in l]
record(dict(label="orphan-sleeps", count=len(sleeps), lines=sleeps[:5]))

# invalid arg plain text check (#274 open): bogus flag
run("arg-bogus-flag", ["--bogus-flag-xyz"], ws)
run("arg-bogus-json", ["-p","--output-format","json","--bogus-flag-xyz","hello"], ws)

# reliability with fixture
state = {"status":200, "cost":0.02, "requests":[]}
class Handler(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        state["requests"].append(body)
        if state["status"]==200:
            payload={"id":"exploration","choices":[{"index":0,"message":{"role":"assistant","content":"fixture response"},"finish_reason":"stop"}],"usage":{"prompt_tokens":10,"completion_tokens":3,"total_tokens":13,"cost":state["cost"]}}
        else:
            payload={"error":{"message":"temporary fixture outage","code":state["status"]}}
        enc=json.dumps(payload).encode()
        self.send_response(state["status"]); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
server = http.server.ThreadingHTTPServer(("127.0.0.1",0), Handler)
thread = threading.Thread(target=server.serve_forever, daemon=True); thread.start()
args = ["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{server.server_port}/v1","--model","fixture-model"]
rel = WORK/"reliability"; rel.mkdir()
try:
    run("budget-zero", args+["--max-budget-usd","0","hello"], rel)
    record(dict(label="budget-zero-request-count", count=len(state["requests"])))
    run("budget-positive", args+["--max-budget-usd","0.01","hello"], rel)
    record(dict(label="budget-positive-count", count=len(state["requests"])))
    state["status"]=503
    run("api-503", args+["hello"], rel)
    state["status"]=200
    run("api-retry", args+["hello"], rel)
    valid = rel/"valid-resume"; valid.mkdir()
    run("valid-create", args+["Remember the marker cedar-842."], valid)
    before=len(state["requests"])
    run("valid-resume", args+["--continue","What was the marker?"], valid)
    record(dict(label="valid-resume-request", requests=state["requests"][before:]))
    for attempt in range(2):
        w = rel/f"corrupt-{attempt}"; w.mkdir()
        run(f"corrupt-{attempt}-create", args+["Remember an important project requirement: never delete customer data."], w)
        transcript = next((w/".agents/sessions").glob("*.jsonl"))
        original = transcript.read_text(); lines = original.splitlines()
        sel = next(i for i,l in enumerate(lines) if "never delete customer data" in l)
        lines[sel] = "{CORRUPTED user message"; damaged = "\n".join(lines)+"\n"; transcript.write_text(damaged)
        before=len(state["requests"])
        run(f"corrupt-{attempt}-continue", args+["--continue","Continue the project."], w)
        after = transcript.read_text()
        record(dict(label=f"corrupt-{attempt}-effects", original=original, damaged=damaged, after=after, overwritten=after!=damaged, requests_made=len(state["requests"])-before, new_requests=state["requests"][before:]))
    # also --resume and --session-id variants on fresh corrupt
    for mode in ["--resume","--session-id"]:
        w = rel/f"corrupt-{mode[2:]}"; w.mkdir()
        run(f"corrupt-{mode[2:]}-create", args+["Remember secret codewords xy-999."], w)
        transcript = next((w/".agents/sessions").glob("*.jsonl"))
        sid = transcript.stem
        original = transcript.read_text(); lines = original.splitlines()
        sel = next((i for i,l in enumerate(lines) if "xy-999" in l), 0)
        lines[sel] = "{CORRUPTED user message"; transcript.write_text("\n".join(lines)+"\n")
        before=len(state["requests"])
        extra = [mode, sid] if mode=="--session-id" else [mode]
        run(f"corrupt-{mode[2:]}-continue", args+extra+["Continue."], w)
        record(dict(label=f"corrupt-{mode[2:]}-requests", count=len(state["requests"])-before, after=transcript.read_text()))
finally:
    server.shutdown(); server.server_close(); thread.join(timeout=10)
    record(dict(label="api-fixture-stopped", requests=len(state["requests"])))

record(dict(label="run-end"))
print("J3 DONE")
