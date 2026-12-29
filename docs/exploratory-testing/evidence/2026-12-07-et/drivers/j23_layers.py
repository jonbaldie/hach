#!/usr/bin/env python3
"""J23: settings layering (user vs project vs local), usage_log project-strip."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j23.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok23"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_","ANTHROPIC_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env,home
def run(label,ws,env,args):
    b=len(REQ); p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=40)
    d=dict(label=label,exit=p.returncode,stdout=p.stdout[:800],stderr=p.stderr[:300],model=(REQ[-1].get("model") if len(REQ)>b else None))
    rec(d); print(label,p.returncode,"model",d["model"],repr(p.stdout[:110]),flush=True)
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk","hi"]
# user layer sets model+llm; project sets model only -> project wins for model, user llm_provider applies
ws,env,home=fresh("j23-layer")
(home/".config"/"hach").mkdir(parents=True); (home/".config"/"hach"/"settings.json").write_text(json.dumps({"llm_provider":"openai-compatible","llm_base_url":f"http://127.0.0.1:{S.server_port}/v1","model":"user-model"}))
(ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_text(json.dumps({"model":"project-model"}))
run("user+project",ws,env,BASE)
# local overrides project
(ws/".hach"/"settings.local.json").write_text(json.dumps({"model":"local-model"}))
run("user+project+local",ws,env,BASE)
# project usage_log stripped? project sets usage_log to ws file; user sets none. If stripped, no file.
logp=ws/"proj-usage.jsonl"
(ws/".hach"/"settings.local.json").write_text(json.dumps({"usage_log":str(logp)}))
run("project-usage-log",ws,env,BASE)
rec(dict(label="project-usage-written",exists=logp.exists()))
# user usage_log works
ulog=home/"user-usage.jsonl"
(home/".config"/"hach"/"settings.json").write_text(json.dumps({"llm_provider":"openai-compatible","llm_base_url":f"http://127.0.0.1:{S.server_port}/v1","model":"user-model","usage_log":str(ulog)}))
run("user-usage-log",ws,env,BASE)
rec(dict(label="user-usage-written",exists=ulog.exists(),content=ulog.read_text()[:200] if ulog.exists() else None))
# --usage-log flag overrides both?
flog=ws/"flag-usage.jsonl"; run("flag-usage",ws,env,BASE+["--usage-log",str(flog)])
rec(dict(label="flag-usage-written",exists=flog.exists()))
# malformed user settings vs project: user malformed -> error even if project fine?
(home/".config"/"hach"/"settings.json").write_text("{not json")
run("bad-user-settings",ws,env,BASE)
S.shutdown(); print("DONE")
