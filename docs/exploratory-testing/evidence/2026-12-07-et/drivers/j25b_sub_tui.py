#!/usr/bin/env python3
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j25.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"TUI-EXTRA"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
root=Path(tempfile.mkdtemp(prefix="hach-et-subtui-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}; ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
SOCK=str(root/"tmux.sock")
def tmux(*a,check=True):
    r=subprocess.run(["tmux","-S",SOCK,"-f","/dev/null","-u",*a],cwd=WS,env=ENV,capture_output=True,text=True,timeout=15)
    if check and r.returncode: raise RuntimeError(f"tmux {a}: {r.stderr}")
    return r.stdout
def pane(): return tmux("capture-pane","-p")
def wait(text,timeout=25):
    dl=time.monotonic()+timeout
    while time.monotonic()<dl:
        p=pane()
        if text in p: return p
        time.sleep(0.05)
    raise TimeoutError(text)
QUEUE.extend([tm([tc("c1","Agent",{"name":"worker","description":"d","prompt":"subtask"})]),an("SUB-RESULT-ABC"),an("main-turn2")])
tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk")
wait("Type a task prompt"); tmux("send-keys","-l","delegate please"); tmux("send-keys","Enter")
time.sleep(4); rec(dict(label="subtui-1",pane=pane(),nreq=len(REQ)))
time.sleep(3); rec(dict(label="subtui-2",pane=pane(),nreq=len(REQ)))
tmux("send-keys","-l","second prompt"); tmux("send-keys","Enter"); time.sleep(3); rec(dict(label="subtui-3",pane=pane(),nreq=len(REQ)))
for i,r in enumerate(REQ): rec(dict(label=f"tui-req-{i}",msgs=r.get("messages")))
tmux("kill-server",check=False); S.shutdown(); print("DONE",len(REQ))
