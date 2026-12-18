#!/usr/bin/env python3
"""J3 TUI via tmux + fixture. Delta-aware waits."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil, socket
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j3.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REPLIES=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=REPLIES.pop(0) if REPLIES else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"default-reply"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
srv=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=srv.serve_forever,daemon=True).start()
def ans(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10,"cost":0.002}}
ROOT=SCRATCH/"work"/"j3tui"; shutil.rmtree(ROOT,ignore_errors=True); ROOT.mkdir(parents=True)
HOME=ROOT/"home"; WS=ROOT/"ws"; HOME.mkdir(); WS.mkdir()
(WS/"tracked.txt").write_text("before-edit\n")
ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}
ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
SOCK=str(ROOT/"tmux.sock")
def tmux(*a,check=True):
    r=subprocess.run(["tmux","-S",SOCK,"-f","/dev/null","-u",*a],cwd=WS,env=ENV,capture_output=True,text=True,timeout=15)
    if check and r.returncode: raise RuntimeError(f"tmux {a}: {r.stderr}")
    return r.stdout
def pane(): return tmux("capture-pane","-p")
def wait(text,timeout=20):
    dl=time.monotonic()+timeout; last=""
    while time.monotonic()<dl:
        last=pane()
        if text in last: return last
        time.sleep(0.05)
    rec(dict(label="wait-timeout",want=text,pane=last)); raise TimeoutError(text)
def send(text): tmux("send-keys","-l",text)
def enter(): tmux("send-keys","Enter")
def esc(): tmux("send-keys","Escape")
REPLIES.extend([ans("TUI-REPLY-ONE"),ans("TUI-REPLY-TWO"),ans("TUI-REPLY-THREE"),ans("TUI-REPLY-FOUR"),ans("TUI-REPLY-FIVE"),ans("TUI-REPLY-SIX")])
tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--permission-mode","dontAsk")
try:
    wait("Type a task prompt"); rec(dict(label="startup-ok"))
    send("first prompt marker-one"); enter(); wait("TUI-REPLY-ONE"); rec(dict(label="prompt1-ok"))
    # /status
    send("/status"); enter(); wait("Status: idle"); p=pane(); rec(dict(label="status-pane",pane=p)); 
    # /cost
    send("/cost"); enter(); time.sleep(1.0); rec(dict(label="cost-pane",pane=pane()))
    # /help overlay
    send("/help"); enter(); wait("Keyboard Guide"); rec(dict(label="help-open",pane=pane())); esc(); time.sleep(0.5)
    wait("Type a task prompt"); rec(dict(label="help-closed"))
    # unknown slash
    send("/nosuchcommand-xyz"); enter(); time.sleep(1.0); rec(dict(label="unknown-slash-pane",pane=pane()))
    # empty enter does nothing / no crash
    enter(); time.sleep(0.5); rec(dict(label="empty-enter-ok",pane=pane()[-500:]))
    # /model
    send("/model"); enter(); time.sleep(1.0); rec(dict(label="model-pane",pane=pane())); esc(); time.sleep(0.5)
    # /diff (no changes yet)
    send("/diff"); enter(); time.sleep(1.0); rec(dict(label="diff-pane",pane=pane())); esc(); time.sleep(0.5)
    # second prompt
    send("second prompt marker-two"); enter(); wait("TUI-REPLY-TWO"); rec(dict(label="prompt2-ok"))
    # /quit
    send("/quit"); enter()
    dl=time.monotonic()+10; dead=False
    while time.monotonic()<dl:
        out=tmux("list-panes","-F","#{pane_dead}",check=False)
        if "1" in out: dead=True; break
        time.sleep(0.1)
    rec(dict(label="quit",dead=dead))
    print("quit dead",dead)
except Exception as e:
    rec(dict(label="error",err=str(e)[:500]))
finally:
    tmux("kill-server",check=False); srv.shutdown(); srv.server_close()
    rec(dict(label="end",requests=len(REQ)))
print("J3 DONE")
