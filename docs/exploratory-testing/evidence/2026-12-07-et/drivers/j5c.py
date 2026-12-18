#!/usr/bin/env python3
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j5.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q-empty"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
ws=SCRATCH/"work"/"j5c-hookfail"; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
for k in list(env):
    if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
(ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_text(json.dumps({"hooks":{"pre_tool_use":[{"handler":{"type":"command","command":"echo hook-crashed-stderr >&2; exit 1"}}]}}))
QUEUE.extend([tm([tc("c1","write_file",{"path":"hooked.txt","content":"x"})]),an("after-hook")])
p=subprocess.run([str(BIN),"--no-tui","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","write"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
rec(dict(label="hookfail-verbose",exit=p.returncode,stdout=p.stdout[:4000],stderr=p.stderr[:2000],file_exists=(ws/"hooked.txt").exists()))
print(p.returncode); print(p.stdout); print("STDERR:",p.stderr)
S.shutdown(); print("J5c DONE")
