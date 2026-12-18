#!/usr/bin/env python3
"""J16: memory files AGENTS.md/CLAUDE.md precedence + --init rerun + output_style/theme settings."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j16.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok16"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name,files=None,settings=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    for rel,content in (files or {}).items():
        p=ws/rel; p.parent.mkdir(parents=True,exist_ok=True); p.write_text(content)
    if settings is not None: (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps(settings))
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args):
    b=len(REQ); p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=40)
    sys0=REQ[b].get("messages",[{}])[0].get("content","") if len(REQ)>b else ""
    d=dict(label=label,exit=p.returncode,stdout=p.stdout[:1500],stderr=p.stderr[:500],nreq=len(REQ)-b,sys0=sys0)
    rec(d); print(label,p.returncode,"req",len(REQ)-b,repr(p.stdout[:120]),flush=True); return d
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","hi"]
ws,env=fresh("j16-agents",{"AGENTS.md":"AGENTS-MEMORY-111\n"})
d=run("agents-md",ws,env,BASE); rec(dict(label="agents-in-sys",hit=("AGENTS-MEMORY-111" in d["sys0"])))
ws,env=fresh("j16-claude",{"CLAUDE.md":"CLAUDE-MEMORY-222\n"})
d=run("claude-md",ws,env,BASE); rec(dict(label="claude-in-sys",hit=("CLAUDE-MEMORY-222" in d["sys0"])))
ws,env=fresh("j16-both",{"AGENTS.md":"AGENTS-MEMORY-111\n","CLAUDE.md":"CLAUDE-MEMORY-222\n"})
d=run("both-md",ws,env,BASE); rec(dict(label="both-hits",agents=("AGENTS-MEMORY-111" in d["sys0"]),claude=("CLAUDE-MEMORY-222" in d["sys0"])))
ws,env=fresh("j16-sub",{"sub/AGENTS.md":"SUB-MEMORY-333\n"})
d=run("subdir-md",ws,env,BASE); rec(dict(label="sub-hit",hit=("SUB-MEMORY-333" in d["sys0"])))
# --init rerun with existing CLAUDE.md
ws,env=fresh("j16-init2",{"CLAUDE.md":"ORIGINAL-CONTENT-999\n"})
run("init-rerun",ws,env,["--init"]); rec(dict(label="init-rerun-content",content=(ws/"CLAUDE.md").read_text()[:500]))
# output_style / theme bogus values in settings
for key,val in [("output_style","bogus-style"),("theme","bogus-theme"),("output_style","concise")]:
    ws,env=fresh(f"j16-{key}",settings={key:val}); run(f"settings-{key}-{val}",ws,env,BASE)
S.shutdown(); print("J16 DONE")
