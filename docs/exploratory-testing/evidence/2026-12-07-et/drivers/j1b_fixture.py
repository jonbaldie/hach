#!/usr/bin/env python3
"""J1b: session storage / add-dir / prompt-words via fixture, HOME in TMPDIR."""
import json, os, subprocess, time, hashlib, http.server, threading, tempfile
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j1b.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
TMPHOME=Path(tempfile.mkdtemp(prefix="hach-et-home-"))
WS=SCRATCH/"work"/"ws1b"; WS.mkdir(parents=True,exist_ok=True)
(WS/"f.txt").write_text("hello\n")
ENV=os.environ.copy()
for k in list(ENV):
    if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): ENV.pop(k,None)
ENV["GHCRTS"]="-N2"; ENV["HOME"]=str(TMPHOME); ENV.pop("CLAUDE_CONFIG_DIR",None)
state={"requests":[]}
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); state["requests"].append(body)
        payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"fixture-ok"},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":2,"total_tokens":7,"cost":0.001}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
srv=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=srv.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--model","fixture-model"]
rec(dict(label="start",home=str(TMPHOME),port=srv.server_port))
def run(label,args,timeout=30):
    before=len(state["requests"]); t0=time.monotonic()
    try:
        p=subprocess.run([str(BIN)]+args,cwd=WS,env=ENV,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:3000],stderr=p.stderr[:2000],elapsed=round(time.monotonic()-t0,2),new_requests=state["requests"][before:])
    except subprocess.TimeoutExpired as e:
        d=dict(label=label,args=args,timeout=timeout,new_requests=state["requests"][before:])
    rec(d); print(label,d.get("exit"),d.get("elapsed"),"req",len(d.get("new_requests",[])),flush=True); return d
run("continue-empty-cleanhome",BASE+["--continue","hello"])
run("resume-empty-cleanhome",BASE+["--resume","hello"])
run("session-random-cleanhome",BASE+["--session-id","no-such-xyz","hello"])
run("normal-create",BASE+["hello world"])
run("goal-bogus-as-prompt",BASE+["goal","bogus"])
run("update-bogus-as-prompt",BASE+["update","bogus"])
run("add-dir-missing-agent",BASE+["--add-dir","/no/such/dir/xyz","hello"])
run("add-dir-file-agent",BASE+["--add-dir",str(WS/"f.txt"),"hello"])
run("add-dir-eq-missing",BASE+["--add-dir=/no/such/dir/xyz","hello"])
# session continue after create
run("continue-after-create",BASE+["--continue","what was first?"])
rec(dict(label="home-tree",files=[str(p.relative_to(TMPHOME)) for p in TMPHOME.rglob("*")][:50]))
srv.shutdown(); srv.server_close(); rec(dict(label="end",total_requests=len(state["requests"]))); print("J1b DONE")
