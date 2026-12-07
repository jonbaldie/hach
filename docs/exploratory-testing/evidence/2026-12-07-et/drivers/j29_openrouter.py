#!/usr/bin/env python3
"""J29: OpenRouter provider over loopback fixture (auth header, model, referer)."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j29.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQS=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQS.append((dict(self.headers),body))
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"or-answer"},"finish_reason":"stop"}],"usage":{"prompt_tokens":3,"completion_tokens":2,"total_tokens":5}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_","ANTHROPIC_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env["OPENROUTER_API_KEY"]="test-key-123"; return ws,env
ws,env=fresh("j29-or")
p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openrouter","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","or-fixture-model","--permission-mode","dontAsk","hi"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
h,b=REQS[0] if REQS else ({},{})
rec(dict(label="openrouter-fixture",exit=p.returncode,stdout=p.stdout[:1000],stderr=p.stderr[:500],auth_header=h.get("Authorization"),model=b.get("model"),extra_headers={k:v for k,v in h.items() if k.lower() in ("http-referer","x-title","user-agent")}))
print(p.returncode,p.stdout[:300],p.stderr[:200])
# missing key
ws,env=fresh("j29-or-nokey"); env.pop("OPENROUTER_API_KEY",None)
p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openrouter","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","m","hi"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
rec(dict(label="openrouter-nokey",exit=p.returncode,stdout=p.stdout[:1000],stderr=p.stderr[:300])); print("nokey",p.returncode,p.stdout[:300])
S.shutdown(); print("DONE")
