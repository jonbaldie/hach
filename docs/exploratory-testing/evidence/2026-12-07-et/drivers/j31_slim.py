#!/usr/bin/env python3
"""J31: slimline tool surface + read-on-demand, /init TUI."""
import json, os, subprocess, http.server, threading, tempfile, shutil, time
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j31.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok31"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True); (ws/"AGENTS.md").write_text("SLIM-MEMORY-MARKER\n")
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); return ws,env
# slimline headless
ws,env=fresh("j31-slim")
p=subprocess.run([str(BIN),"-p","--output-format","json","--slimline","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","hi"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
tools=[t["function"]["name"] for t in REQ[-1].get("tools",[])] if REQ else []
sys0=REQ[-1].get("messages",[{}])[0].get("content","") if REQ else ""
rec(dict(label="slimline",exit=p.returncode,tools=tools,agents_in_sys=("SLIM-MEMORY-MARKER" in sys0),syslen=len(sys0)))
print("slim",p.returncode,tools,"agents-in-sys",("SLIM-MEMORY-MARKER" in sys0))
# normal for comparison
ws,env=fresh("j31-normal"); REQ.clear()
p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","hi"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
tools=[t["function"]["name"] for t in REQ[-1].get("tools",[])] if REQ else []
sys0=REQ[-1].get("messages",[{}])[0].get("content","") if REQ else ""
rec(dict(label="normal",exit=p.returncode,ntools=len(tools),agents_in_sys=("SLIM-MEMORY-MARKER" in sys0),syslen=len(sys0)))
print("normal",p.returncode,len(tools),"agents-in-sys",("SLIM-MEMORY-MARKER" in sys0))
S.shutdown(); print("DONE")
