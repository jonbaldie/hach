#!/usr/bin/env python3
"""J14: run_command edges, append-system-prompt, usage-log, subagent tool surface."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j14.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/("j14r-"+name); shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); env["MY_SECRET_TOKEN"]="shh-secret-123"; return ws,env
def run(label,ws,env,args,queue,timeout=90):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,exit=p.returncode,stdout=p.stdout[:2500],stderr=p.stderr[:800],nreq=len(REQ)-b)
    except subprocess.TimeoutExpired:
        d=dict(label=label,timeout=True,nreq=len(REQ)-b)
    if len(REQ)>b+1: d["tool_result"]=REQ[b+1].get("messages",[{}])[-1]
    d["sys0"]=(REQ[b].get("messages",[{}])[0].get("content","")[:400] if len(REQ)>b else None)
    rec(d); print(label,d.get("exit"),"req",d.get("nreq"),repr(str(d.get("stdout"))[:130]),flush=True); return d
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk"]
# run_command: env leak? exit code surface? large output? sleep vs exec timeout?
ws,env=fresh("j14-cmd")
run("cmd-env",ws,env,BASE+["go"],[tm([tc("c1","run_command",{"command":"echo TOKEN=$MY_SECRET_TOKEN"})]),an()])
run("cmd-fail-exit",ws,env,BASE+["go"],[tm([tc("c1","run_command",{"command":"exit 7"})]),an()])
run("cmd-big-output",ws,env,BASE+["go"],[tm([tc("c1","run_command",{"command":"python3 -c \"print('x'*200000)\""})]),an()])
run("cmd-sleep",ws,env,BASE+["--exec-timeout","2","go"],[tm([tc("c1","run_command",{"command":"sleep 30"})]),an()],timeout=60)
run("cmd-stderr",ws,env,BASE+["go"],[tm([tc("c1","run_command",{"command":"echo out; echo err >&2"})]),an()])
# append system prompt
ws,env=fresh("j14-append")
d=run("append-sysprompt",ws,env,BASE+["--append-system-prompt","APPENDED-MARKER-42","go"],[an()])
rec(dict(label="append-effective",has_marker=("APPENDED-MARKER-42" in (d.get("sys0") or ""))))
# usage log
ws,env=fresh("j14-usage"); logp=ws/"usage.jsonl"
run("usage-log",ws,env,BASE+["--usage-log",str(logp),"go"],[an("usage-ans")])
rec(dict(label="usage-log-content",content=logp.read_text()[:1000] if logp.exists() else None))
# subagent-ish tools offered: inspect tool list
ws,env=fresh("j14-toolslist"); run("tools-list",ws,env,BASE+["go"],[an()])
if REQ: rec(dict(label="tool-names",tools=[t["function"]["name"] for t in REQ[-1].get("tools",[])]))
S.shutdown(); print("J14 DONE")
