#!/usr/bin/env python3
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j12.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok12b"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name,settings=None,dotenv=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    if settings is not None: (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps(settings))
    if dotenv is not None: (ws/".env").write_text(dotenv)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_","ANTHROPIC_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args):
    b=len(REQ); p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=40)
    d=dict(label=label,exit=p.returncode,stdout=p.stdout[:1200],stderr=p.stderr[:400],nreq=len(REQ)-b,model=(REQ[-1].get("model") if len(REQ)>b else None))
    rec(d); print(label,p.returncode,"req",len(REQ)-b,"model",d["model"],repr(p.stdout[:150]),flush=True)
URL=f"http://127.0.0.1:{S.server_port}/v1"
# A: settings only provider+model+base_url?)
ws,env=fresh("j12c-setonly",{"llm_provider":"openai-compatible","model":"settings-model","llm_base_url":URL})
run("A-settings-provider+model+baseurl",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# B: settings provider+model only (no base_url)
ws,env=fresh("j12c-setprov",{"llm_provider":"openai-compatible","model":"settings-model"})
run("B-settings-provider+model",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# C: settings provider only
ws,env=fresh("j12c-setprov2",{"llm_provider":"openai-compatible"})
run("C-settings-provider-only",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# D: no settings, .env only
ws,env=fresh("j12c-envonly",None,f"OPENAI_BASE_URL={URL}\nOPENAI_MODEL=env-model\n")
run("D-env-only",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# E: .env sets HACH_PROVIDER?
ws,env=fresh("j12c-envprov",None,f"HACH_PROVIDER=openai-compatible\nOPENAI_BASE_URL={URL}\nOPENAI_MODEL=env-model\n")
run("E-env-hachprovider",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# F: settings model only (provider default openrouter, expect key error - control)
ws,env=fresh("j12c-setmodel",{"model":"settings-model"})
run("F-settings-model-only",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
S.shutdown(); print("DONE")
