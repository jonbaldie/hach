#!/usr/bin/env python3
"""J20: invalid UTF-8 in various inputs - look for uncaught exceptions (adjacency to #499)."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j20.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok20"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,timeout=30):
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,timeout=timeout)
        out=(p.stdout+p.stderr).decode("utf-8",errors="replace")
        d=dict(label=label,exit=p.returncode,output=out[:1500])
    except subprocess.TimeoutExpired:
        d=dict(label=label,timeout=True)
    rec(d); print(label,d.get("exit"),"TO" if d.get("timeout") else repr(str(d.get("output"))[:150]),flush=True)
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","hi"]
BAD=b"\xff\xfe invalid \xc3\x28 bytes"
ws,env=fresh("j20-agents-utf8"); (ws/"AGENTS.md").write_bytes(BAD); run("agents-utf8",ws,env,BASE)
ws,env=fresh("j20-claude-utf8"); (ws/"CLAUDE.md").write_bytes(BAD); run("claude-utf8",ws,env,BASE)
ws,env=fresh("j20-settings-utf8"); (ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_bytes(BAD); run("settings-utf8",ws,env,BASE)
ws,env=fresh("j20-env-utf8"); (ws/".env").write_bytes(BAD); run("dotenv-utf8",ws,env,["--version"])
ws,env=fresh("j20-skill-utf8"); sk=ws/".claude"/"skills"/"s1"; sk.mkdir(parents=True); (sk/"SKILL.md").write_bytes(BAD); run("skill-utf8",ws,env,BASE)
ws,env=fresh("j20-exec-utf8"); run("exec-in-env",ws,env,["--exec","echo hi"])
S.shutdown(); print("DONE")
