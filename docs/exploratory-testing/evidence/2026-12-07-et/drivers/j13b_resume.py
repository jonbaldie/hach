#!/usr/bin/env python3
import json, os, subprocess, time, http.server, threading, tempfile, shutil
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
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"RESUME-REPLY"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
root=Path(tempfile.mkdtemp(prefix="hach-et-resume-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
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
# session 1: prompt + quit (saves)
start(); wait("Type a task prompt"); send("first session prompt"); enter(); wait("RESUME-REPLY"); send("/quit"); enter(); time.sleep(1.5); tmux("kill-server",check=False)
# relaunch with --resume -> picker?
start("--resume"); time.sleep(2.0); rec(dict(label="resume-picker",pane=pane()))
tmux("send-keys","Enter"); time.sleep(1.5); rec(dict(label="resume-after-enter",pane=pane()))
tmux("send-keys","Escape"); time.sleep(0.8); rec(dict(label="resume-esc",pane=pane()))
tmux("kill-server",check=False)
# /resume slash command
start(); wait("Type a task prompt"); send("/resume"); enter(); time.sleep(1.5); rec(dict(label="resume-slash",pane=pane()))
tmux("send-keys","Escape"); time.sleep(0.5); tmux("kill-server",check=False)
S.shutdown(); print("DONE")

# --- second session + picker check ---
root2=Path(tempfile.mkdtemp(prefix="hach-et-resume2-")); HOME=root2/"home"; WS=root2/"ws"; HOME.mkdir(); WS.mkdir()
ENV2=dict(ENV); ENV2["HOME"]=str(HOME); SOCK=str(root2/"tmux.sock")
def tmux2(*a,check=True):
    r=subprocess.run(["tmux","-S",SOCK,"-f","/dev/null","-u",*a],cwd=WS,env=ENV2,capture_output=True,text=True,timeout=15)
    if check and r.returncode: raise RuntimeError(f"tmux2 {a}: {r.stderr}")
    return r.stdout
def pane2(): return tmux2("capture-pane","-p")
def wait2(text,timeout=20):
    dl=time.monotonic()+timeout
    while time.monotonic()<dl:
        p=pane2()
        if text in p: return p
        time.sleep(0.05)
    raise TimeoutError(text)
def start2(*extra): tmux2("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk",*extra)
# S was shut down; restart fixture
S2=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S2.serve_forever,daemon=True).start()
