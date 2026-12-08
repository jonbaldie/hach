#!/usr/bin/env python3
"""J17: TUI goal cycle (/goal set, prompt, judge reply), /plan, ExitPlanMode."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j17.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"GOAL-DEFAULT-REPLY"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10}}
root=Path(tempfile.mkdtemp(prefix="hach-et-goaltui-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
(HOME/".hach").mkdir(exist_ok=True)
subprocess.run([str(BIN),"goal","trust"],env={**os.environ,"HOME":str(HOME),"GHCRTS":"-N2"},cwd=WS,capture_output=True,timeout=30)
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
def send(t): tmux("send-keys","-l",t)
def enter(): tmux("send-keys","Enter")
QUEUE.extend([an("GOAL-WORK-REPLY"),an("GOAL-MET-REPLY judge says met? default fixture says text")])
rec(dict(label="trust-out",out=subprocess.run([str(BIN),"goal","status"],env={**os.environ,"HOME":str(HOME),"GHCRTS":"-N2"},cwd=WS,capture_output=True,text=True,timeout=30).stdout))
tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk")
wait("Type a task prompt")
send("/goal finish the widget"); enter(); time.sleep(1.5)
try: rec(dict(label="goal-set",pane=pane()))
except Exception as e: rec(dict(label="goal-set-DEAD",err=str(e),sessions=tmux("list-sessions",check=False)))
send("build widget now"); enter()
time.sleep(6); rec(dict(label="goal-after",pane=pane(),nreq=len(REQ)))
send("/plan"); enter(); time.sleep(1.0); rec(dict(label="plan-cmd",pane=pane()))
send("/quit"); enter(); time.sleep(1.2); tmux("kill-server",check=False)
S.shutdown(); print("DONE",len(REQ))
