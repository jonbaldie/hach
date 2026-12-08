#!/usr/bin/env python3
"""J30: EnterPlanMode/ExitPlanMode, Enter/ExitWorktree tools headless."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j30.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q30"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done30"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    subprocess.run(["git","init","-q"],cwd=ws); (ws/"a.txt").write_text("a\n"); subprocess.run(["git","add","a.txt"],cwd=ws); subprocess.run(["git","-c","user.name=t","-c","user.email=t@t","commit","-qm","init"],cwd=ws)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); return ws,env
def run(label,ws,env,queue):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    tr=REQ[b+1].get("messages",[{}])[-1] if len(REQ)>b+1 else None
    d=dict(label=label,exit=p.returncode,stdout=p.stdout[:800],tool_result=tr,files=sorted(str(p.relative_to(ws)) for p in ws.rglob("*") if ".git/" not in str(p))[:20])
    rec(d); print(label,p.returncode,repr(str(tr))[:200],d["files"][:8],flush=True)
ws,env=fresh("j30-plan"); run("enter-plan",ws,env,[tm([tc("c1","EnterPlanMode",{})]),an()])
ws,env=fresh("j30-exitplan"); run("exit-plan",ws,env,[tm([tc("c1","ExitPlanMode",{})]),an()])
ws,env=fresh("j30-wt"); run("enter-wt",ws,env,[tm([tc("c1","EnterWorktree",{"name":"wt1"})]),tm([tc("c2","ExitWorktree",{})]),an()])
S.shutdown(); print("DONE")
