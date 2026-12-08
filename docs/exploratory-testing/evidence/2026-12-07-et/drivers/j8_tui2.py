#!/usr/bin/env python3
"""J8: TUI /doctor /tasks /copy /clear /compact /theme, deny approval."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j8.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REPLIES=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=REPLIES.pop(0) if REPLIES else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"default-reply"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def ans(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10}}
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def session(name,replies,extra):
    root=Path(tempfile.mkdtemp(prefix=f"hach-et-{name}-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
    ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}; ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
    SOCK=str(root/"tmux.sock"); REPLIES.clear(); REPLIES.extend(replies)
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
    tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1",*extra)
    return root,WS,tmux,pane,wait,lambda t: tmux("send-keys","-l",t),lambda: tmux("send-keys","Enter")
# slash commands
root,WS,tmux,pane,wait,send,enter=session("slash",[ans("SLASH-REPLY")],["--permission-mode","dontAsk"])
wait("Type a task prompt"); send("hello there"); enter(); wait("SLASH-REPLY")
for cmd,label in [("/doctor","doctor"),("/tasks","tasks"),("/theme","theme"),("/memory","memory"),("/config","config"),("/context","context"),("/permissions","permissions")]:
    send(cmd); enter(); time.sleep(1.2); rec(dict(label=label,pane=pane()))
send("/copy"); enter(); time.sleep(1.2); rec(dict(label="copy",pane=pane()))
send("/compact"); enter(); time.sleep(1.5); rec(dict(label="compact",pane=pane()))
send("/clear"); enter(); time.sleep(1.2); rec(dict(label="clear",pane=pane()))
send("/quit"); enter(); time.sleep(1.5); tmux("kill-server",check=False)
# deny approval
root,WS,tmux,pane,wait,send,enter=session("deny",[tm([tc("c1","write_file",{"path":"denied.txt","content":"x"})]),ans("AFTER-DENY")],["--permission-mode","default"])
wait("Type a task prompt"); send("write file"); enter(); time.sleep(2.5); rec(dict(label="deny-pane",pane=pane()))
tmux("send-keys","n"); time.sleep(2.0); rec(dict(label="deny-after",pane=pane(),file_exists=(WS/"denied.txt").exists()))
tmux("kill-server",check=False)
S.shutdown(); rec(dict(label="end",requests=len(REQ))); print("J8 DONE")
