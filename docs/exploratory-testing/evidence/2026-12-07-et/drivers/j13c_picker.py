#!/usr/bin/env python3
import json, os, subprocess, time, http.server, threading, tempfile
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j13.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"PICK-REPLY"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
root=Path(tempfile.mkdtemp(prefix="hach-et-picker-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}; ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
SOCK=str(root/"tmux.sock")
def tmux(*a,check=True):
    r=subprocess.run(["tmux","-S",SOCK,"-f","/dev/null","-u",*a],cwd=WS,env=ENV,capture_output=True,text=True,timeout=15)
    if check and r.returncode: raise RuntimeError(f"tmux {a}: {r.stderr}")
    return r.stdout
def pane(): return tmux("capture-pane","-p")
def wait(text,timeout=20):
    dl=time.monotonic()+timeout
    while time.monotonic()<dl:
        p=pane()
        if text in p: return p
        time.sleep(0.05)
    raise TimeoutError(text)
def start(*extra): tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk",*extra)
def send(t): tmux("send-keys","-l",t)
def enter(): tmux("send-keys","Enter")
for marker in ["alpha session","beta session"]:
    start(); wait("Type a task prompt"); send(marker); enter(); wait("PICK-REPLY"); send("/quit"); enter(); time.sleep(1.5); tmux("kill-server",check=False)
start("--resume"); time.sleep(2.5); rec(dict(label="picker-2sessions",pane=pane()))
tmux("send-keys","Down"); time.sleep(0.6); rec(dict(label="picker-down",pane=pane()))
tmux("send-keys","Enter"); time.sleep(1.5); rec(dict(label="picker-chosen",pane=pane()))
tmux("kill-server",check=False); S.shutdown(); print("DONE")
