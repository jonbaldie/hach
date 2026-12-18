#!/usr/bin/env python3
"""J34: working_directories control - valid dir readable, missing dir accepted (extends #501)."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j34.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q34"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done34"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def run(label,ws,env,target):
    QUEUE.clear(); QUEUE.extend([tm([tc("c1","read_file",{"path":target})]),an()]); b=len(REQ)
    p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    tr=REQ[b+1].get("messages",[{}])[-1] if len(REQ)>b+1 else None
    d=dict(label=label,exit=p.returncode,tool_result=tr); rec(d); print(label,p.returncode,repr(str(tr))[:180],flush=True)
def fresh(name,wd):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps({"working_directories":[wd]}))
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); return ws,env
extra=SCRATCH/"work"/"j34-extra"; shutil.rmtree(extra,ignore_errors=True); extra.mkdir(parents=True); (extra/"note.txt").write_text("extra-note\n")
ws,env=fresh("j34-valid",str(extra)); run("wd-valid-readable",ws,env,str(extra/"note.txt"))
ws,env=fresh("j34-missing",str(SCRATCH/"work"/"j34-does-not-exist")); run("wd-missing-accepted",ws,env,str(SCRATCH/"work"/"j34-does-not-exist"/"x.txt"))
S.shutdown(); print("DONE")
