#!/usr/bin/env python3
"""J19: observe PushNotification truncation/NUL (open #489/#490) - macOS native, may need permission."""
import json, os, subprocess, http.server, threading, tempfile, shutil, time
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j19.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q19"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done19"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); return ws,env
def run(label,ws,env,args,timeout=60):
    QUEUE.clear(); QUEUE.extend([tm([tc("c1","PushNotification",args)]),an()]); b=len(REQ)
    p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
    d=dict(label=label,args={k:(v[:80]+"..." if isinstance(v,str) and len(v)>80 else v) for k,v in args.items()},exit=p.returncode,stdout=p.stdout[:1500],stderr=p.stderr[:800])
    if len(REQ)>b+1: d["tool_result"]=REQ[b+1].get("messages",[{}])[-1]
    rec(d); print(label,p.returncode,repr(p.stdout[:150]),flush=True)
ws,env=fresh("j19-short"); run("short",ws,env,{"title":"T","message":"hello"})
ws,env=fresh("j19-long"); run("long-500",ws,env,{"title":"T","message":"x"*500})
ws,env=fresh("j19-nul"); run("nul",ws,env,{"title":"T","message":"a"+chr(0)+"b"})
ws,env=fresh("j19-empty"); run("empty-msg",ws,env,{"title":"T","message":""})
S.shutdown(); print("DONE")
