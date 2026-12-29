#!/usr/bin/env python3
"""J21: huge memory file, cross-workspace session resume, giant session line."""
import json, os, subprocess, http.server, threading, tempfile, shutil, time
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j21.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok21"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,timeout=60):
    b=len(REQ); t=time.time()
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,exit=p.returncode,secs=round(time.time()-t,1),stdout=p.stdout[:1000],stderr=p.stderr[:500],nreq=len(REQ)-b,syslen=(len(REQ[b].get("messages",[{}])[0].get("content","")) if len(REQ)>b else None))
    except subprocess.TimeoutExpired:
        d=dict(label=label,timeout=True,secs=timeout)
    rec(d); print(label,d.get("exit"),d.get("secs"),"syslen",d.get("syslen"),repr(str(d.get("stdout"))[:110]),flush=True)
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","hi"]
# 5MB AGENTS.md
ws,env=fresh("j21-bigagents"); (ws/"AGENTS.md").write_text("x"*5_000_000+"\nMEMORY-END-MARKER\n"); run("big-agents-5mb",ws,env,BASE)
# cross-workspace resume: session created in wsA, continue from wsB (same HOME)
wsA,envA=fresh("j21-wsA"); wsB,envB=fresh("j21-wsB")
# share HOME
home=Path(envA["HOME"]); envB=dict(envB); envB["HOME"]=str(home)
run("wsA-create",wsA,envA,BASE)
run("wsB-continue",wsB,envB,BASE+["--continue"])
# session with giant line: append huge garbage JSON line then continue
files=list((home/".hach"/"sessions").rglob("*.jsonl"))
if files:
    f=files[0]
    with f.open("a") as fh: fh.write('{"role":"assistant","content":"'+("y"*2_000_000)+'"}'+"\n")
    run("giant-line-continue",wsA,envA,BASE+["--continue"])
S.shutdown(); print("DONE")
