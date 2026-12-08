#!/usr/bin/env python3
"""J3b TUI replay in TMPDIR: /diff git vs nongit, approval, session-save."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j3b.jsonl"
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
def ans(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10}}
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def start_tui(root,extra_args):
    HOME=root/"home"; WS=root/"ws"; HOME.mkdir(parents=True); WS.mkdir(parents=True)
    ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}
    ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
    SOCK=str(root/"tmux.sock")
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
        raise TimeoutError(text+"\n"+last)
    tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{srv.server_port}/v1",*extra_args)
    return HOME,WS,tmux,pane,wait,lambda t: tmux("send-keys","-l",t),lambda: tmux("send-keys","Enter"),lambda: tmux("send-keys","Escape")
# --- A: git workspace, /diff with change ---
root=Path(tempfile.mkdtemp(prefix="hach-et-git-")); rec(dict(label="A-root",root=str(root)))
REPLIES.extend([ans("A-REPLY")])
HOME,WS,tmux,pane,wait,send,enter,esc=start_tui(root,["--permission-mode","dontAsk"])
subprocess.run(["git","init","-q"],cwd=WS); (WS/"f.txt").write_text("v1\n"); subprocess.run(["git","add","f.txt"],cwd=WS); subprocess.run(["git","-c","user.name=t","-c","user.email=t@t","commit","-qm","init"],cwd=WS)
(WS/"f.txt").write_text("v2-changed\n")
wait("Type a task prompt"); send("/diff"); enter(); time.sleep(1.5); rec(dict(label="A-diff-git",pane=pane()))
send("/exit"); enter(); time.sleep(1.5)
dead="pane" not in subprocess.run(["tmux","-S",str(root/"tmux.sock"),"list-sessions"],capture_output=True,text=True).stdout
rec(dict(label="A-exit",dead_or_gone=dead)); tmux("kill-server",check=False)
# --- B: non-git workspace, /diff ---
root=Path(tempfile.mkdtemp(prefix="hach-et-nongit-")); rec(dict(label="B-root",root=str(root)))
REPLIES.clear(); REPLIES.extend([ans("B-REPLY")])
HOME,WS,tmux,pane,wait,send,enter,esc=start_tui(root,["--permission-mode","dontAsk"])
(WS/"f.txt").write_text("plain\n")
wait("Type a task prompt"); send("hello prompt"); enter(); wait("B-REPLY")
p=pane(); rec(dict(label="B-session-save-check",has_save_error=("Session save error" in p),pane_tail=p[-800:]))
send("/diff"); enter(); time.sleep(1.5); rec(dict(label="B-diff-nongit",pane=pane()))
tmux("send-keys","C-q"); time.sleep(1.5); rec(dict(label="B-ctrlq-done"))
tmux("kill-server",check=False)
# --- C: approval dialog default mode ---
root=Path(tempfile.mkdtemp(prefix="hach-et-approve-")); rec(dict(label="C-root",root=str(root)))
REPLIES.clear(); REPLIES.extend([tm([tc("c1","write_file",{"path":"approved.txt","content":"approved-content"})]),ans("APPROVAL-REPLY")])
HOME,WS,tmux,pane,wait,send,enter,esc=start_tui(root,["--permission-mode","default"])
wait("Type a task prompt"); send("write a file please"); enter(); time.sleep(2.5); rec(dict(label="C-approval-pane",pane=pane()))
# approve with y? try common keys: send 'y'
tmux("send-keys","y"); time.sleep(2.0); rec(dict(label="C-after-y",pane=pane(),file_exists=(WS/"approved.txt").exists(),content=(WS/"approved.txt").read_text() if (WS/"approved.txt").exists() else None))
tmux("kill-server",check=False)
srv.shutdown(); srv.server_close(); rec(dict(label="end",requests=len(REQ))); print("J3b DONE")
