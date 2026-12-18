#!/usr/bin/env python3
"""J13: TUI /mcp /plugin /reload-skills with broken MCP, slimline, resume picker."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j13.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REPLIES=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        payload=REPLIES.pop(0) if REPLIES else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"default-reply"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def ans(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10}}
def session(name,replies,extra,setup=None,w=40,h=130):
    root=Path(tempfile.mkdtemp(prefix=f"hach-et-{name}-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
    if setup: setup(WS,HOME)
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
    tmux("new-session","-d","-s","et","-x",str(w),"-y",str(h),str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1",*extra)
    return root,WS,tmux,pane,wait,lambda t: tmux("send-keys","-l",t),lambda: tmux("send-keys","Enter")
def broken_mcp(ws,home):
    (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps({"mcpServers":{"bad":{"command":"/no/such/mcp-binary-xyz","args":[]}}}))
root,WS,tmux,pane,wait,send,enter=session("mcp",[ans("MCP-REPLY")],["--permission-mode","dontAsk"],setup=broken_mcp)
wait("Type a task prompt"); send("/mcp"); enter(); time.sleep(1.5); rec(dict(label="mcp-pane",pane=pane()))
send("/plugin"); enter(); time.sleep(1.2); rec(dict(label="plugin-pane",pane=pane()))
send("/reload-skills"); enter(); time.sleep(1.2); rec(dict(label="reload-pane",pane=pane()))
send("hi mcp"); enter(); wait("MCP-REPLY"); send("/quit"); enter(); time.sleep(1.2); tmux("kill-server",check=False)
# slimline
root,WS,tmux,pane,wait,send,enter=session("slim",[ans("SLIM-REPLY")],["--permission-mode","dontAsk","--slimline"])
wait("Type a task prompt"); rec(dict(label="slim-start",pane=pane()))
send("hi slim"); enter(); wait("SLIM-REPLY"); send("/quit"); enter(); time.sleep(1.2); tmux("kill-server",check=False)
# resume picker: create session headlessly first? Use TUI session then /resume in new TUI with same HOME/WS - manual below
S.shutdown(); rec(dict(label="end")); print("J13 DONE")
