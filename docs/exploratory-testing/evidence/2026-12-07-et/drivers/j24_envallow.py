#!/usr/bin/env python3
"""J24: env_allowlist effect on run_command env + hooks env."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j24.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q24"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done24"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name,settings=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    if settings is not None: (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps(settings))
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env["MY_SECRET_TOKEN"]="shh-secret-123"; env["MY_PUBLIC_VAR"]="public-456"; return ws,env
def run(label,ws,env,queue):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    tr=REQ[b+1].get("messages",[{}])[-1] if len(REQ)>b+1 else None
    d=dict(label=label,exit=p.returncode,tool_result=tr); rec(d); print(label,p.returncode,repr(str(tr))[:280],flush=True)
TOOLQ=[tm([tc("c1","run_command",{"command":"echo SECRET=$MY_SECRET_TOKEN PUBLIC=$MY_PUBLIC_VAR PATHSET=${PATH:+yes}"})]),an()]
ws,env=fresh("j24-allow",{"env_allowlist":["MY_PUBLIC_VAR"]}); run("allowlist-public-only",ws,env,TOOLQ)
ws,env=fresh("j24-allow2",{"env_allowlist":["MY_SECRET_TOKEN","MY_PUBLIC_VAR"]}); run("allowlist-both",ws,env,TOOLQ)
ws,env=fresh("j24-noallow"); run("no-allowlist-default",ws,env,TOOLQ)
S.shutdown(); print("DONE")
