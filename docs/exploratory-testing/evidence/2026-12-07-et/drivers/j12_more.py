#!/usr/bin/env python3
"""J12: .env precedence, --init, auth subcommands, MCP/plugin stubs, resume picker."""
import json, os, subprocess, http.server, threading, tempfile, shutil, time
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
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok12"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_","ANTHROPIC_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,timeout=40):
    b=len(REQ)
    p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
    d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:2500],stderr=p.stderr[:800],nreq=len(REQ)-b)
    rec(d); print(label,p.returncode,"req",len(REQ)-b,repr(p.stdout[:160]),repr(p.stderr[:120]),flush=True); return d
# .env precedence: .env sets model/provider; settings sets different; flag absent
ws,env=fresh("j12-env")
(ws/".env").write_text(f"OPENAI_BASE_URL=http://127.0.0.1:{S.server_port}/v1\nOPENAI_MODEL=env-model\n")
(ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps({"model":"settings-model","provider":"openai-compatible"}))
run("dotenv-vs-settings",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
if REQ: rec(dict(label="dotenv-model-used",model=REQ[-1].get("model")))
# .env with syntax errors / quotes
ws,env=fresh("j12-env2"); (ws/".env").write_text("this is = not valid dotenv ???\nOPENAI_BASE_URL=\"http://127.0.0.1:%d/v1\"\nOPENAI_MODEL='quoted-model'\n"%S.server_port)
run("dotenv-quotes",ws,env,["-p","--output-format","json","--provider","openai-compatible","--permission-mode","dontAsk","hi"])
if REQ: rec(dict(label="dotenv-quoted-model",model=REQ[-1].get("model")))
# --init
ws,env=fresh("j12-init"); run("init",ws,env,["--init"])
rec(dict(label="init-files",files=sorted(str(p.relative_to(ws)) for p in ws.rglob("*") if p.is_file())))
# auth subcommands with empty home
ws,env=fresh("j12-auth")
for a in [["auth"],["auth","status"],["auth","logout"],["auth","bogus"],["goal"],["goal","status"],["goal","bogus2"]]:
    run(" ".join(a),ws,env,a)
# MCP broken server in settings
ws,env=fresh("j12-mcp"); (ws/".hach").mkdir(exist_ok=True)
(ws/".hach"/"settings.json").write_text(json.dumps({"mcpServers":{"bad":{"command":"/no/such/mcp-binary-xyz","args":[]}}}))
run("mcp-broken-headless",ws,env,["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","hi"])
S.shutdown(); print("J12 DONE")
