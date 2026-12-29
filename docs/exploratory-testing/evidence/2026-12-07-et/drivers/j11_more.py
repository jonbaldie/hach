#!/usr/bin/env python3
"""J11: long filename, plan mode, autocompact trigger, goal interrupt TUI kwarg, session ladder."""
import json, os, subprocess, http.server, threading, tempfile, shutil, time
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j11.jsonl"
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
def an(t="done",pt=5): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":pt,"completion_tokens":5,"total_tokens":pt+5}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,queue):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=90)
    reqs=REQ[b:]; d=dict(label=label,exit=p.returncode,stdout=p.stdout[:2000],stderr=p.stderr[:800],nreq=len(reqs))
    if len(reqs)>=2: d["tool_result"]=reqs[-1].get("messages",[{}])[-1]
    d["sys0"]=reqs[0].get("messages",[{}])[0].get("content","")[:300] if reqs else None
    rec(d); print(label,p.returncode,"req",len(reqs),repr(p.stdout[:140]),flush=True); return d
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk"]
# 260-char filename
ws,env=fresh("j11-longname"); run("longname-260",ws,env,BASE+["go"],[tm([tc("c1","write_file",{"path":"a"*260+".txt","content":"x"})]),an()])
# plan mode: write should be blocked?
ws,env=fresh("j11-plan"); run("plan-write",ws,env,BASE+["--permission-mode","plan","go"],[tm([tc("c1","write_file",{"path":"p.txt","content":"x"})]),an()])
# autocompact: tiny threshold, large context -> compaction request?
ws,env=fresh("j11-autocompact")
run("autocompact-1k",ws,env,BASE+["--autocompact","1k","go"],[tm([tc("c1","read_file",{"path":"f.txt"})]),an("post-compact",pt=5000)])
# session ladder: create 3 sessions, --continue picks latest
ws,env=fresh("j11-ladder")
for i in range(3): run(f"ladder-{i}",ws,env,BASE+[f"marker-{i}"],[an(f"A{i}")])
run("ladder-continue",ws,env,BASE+["--continue","what did I say?"],[an("cont-ans")])
if REQ: rec(dict(label="ladder-continue-msgs",msgs=REQ[-1].get("messages")))
S.shutdown(); print("J11 DONE")
