#!/usr/bin/env python3
"""J33: HACH_GOAL_TRUST env precedence + malformed JSON + settings.local gate."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j33.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok33"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name,extra_env=None,files=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    for rel,c in (files or {}).items():
        p=ws/rel; p.parent.mkdir(parents=True,exist_ok=True); p.write_text(c)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
    if extra_env: env.update(extra_env)
    return ws,env
def run(label,ws,env,args=None,timeout=40):
    b=len(REQ); p=subprocess.run([str(BIN)]+(args or ["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","/goal do widget stuff"]),cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
    d=dict(label=label,exit=p.returncode,stdout=p.stdout[:1200],stderr=p.stderr[:400],nreq=len(REQ)-b); rec(d); print(label,p.returncode,"req",len(REQ)-b,repr(p.stdout[:180]),flush=True)
# baseline: .hach/settings present, no trust -> gate refusal expected
ws,env=fresh("j33r-baseline",files={".hach/settings.json":"{}"}); run("baseline-untrusted",ws,env)
# env trust true for ws
ws,env=fresh("j33r-envtrue",files={".hach/settings.json":"{}"},extra_env={"HACH_GOAL_TRUST":json.dumps({"/PLACEHOLDER":True})})
# need real path: rebuild env with ws path
env["HACH_GOAL_TRUST"]=json.dumps({str(ws.resolve()):True}); run("env-trust-true",ws,env)
# env trust false nearer than parent true: parent dir true, ws false
parent=ws.parent
env["HACH_GOAL_TRUST"]=json.dumps({str(parent.resolve()):True,str(ws.resolve()):False}); run("env-nearer-false",ws,env)
# malformed env JSON
env["HACH_GOAL_TRUST"]="{not json"; run("env-malformed",ws,env)
# env trust with .env trying to set it (should be ignored - workspace .env cannot set)
ws,env=fresh("j33r-dotenv",files={".hach/settings.json":"{}", ".env":"HACH_GOAL_TRUST={\"/tmp\":true}\n"}); run("dotenv-trust-ignored",ws,env)
# goal trust via env + /goal status query in headless
ws,env=fresh("j33r-status",files={".hach/settings.json":"{}"})
env["HACH_GOAL_TRUST"]=json.dumps({str(ws.resolve()):True}); run("status-query",ws,env)
S.shutdown(); print("DONE")
