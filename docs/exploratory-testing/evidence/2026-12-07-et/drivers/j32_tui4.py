#!/usr/bin/env python3
"""J32: TUI /init, /fewer-permission-prompts, approval flow with real file check."""
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j32.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"J32-REPLY"},"finish_reason":"stop"}],"usage":{"prompt_tokens":2,"completion_tokens":2,"total_tokens":4}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":7,"completion_tokens":3,"total_tokens":10}}
root=Path(tempfile.mkdtemp(prefix="hach-et-tui4-")); HOME=root/"home"; WS=root/"ws"; HOME.mkdir(); WS.mkdir()
ENV={k:os.environ[k] for k in ("PATH","LANG","LC_ALL","TMPDIR") if k in os.environ}; ENV.update(HOME=str(HOME),TERM="xterm-256color",GHCRTS="-N2")
SOCK=str(root/"tmux.sock"); QUEUE.extend([tm([tc("c1","write_file",{"path":"approved.txt","content":"yes-data"})]),an("AFTER-APPROVE")])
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
tmux("new-session","-d","-s","et","-x","40","-y","130",str(BIN),"--provider","openai-compatible","--model","fixture-model","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","default")
wait("Type a task prompt")
tmux("send-keys","-l","/init"); tmux("send-keys","Enter"); time.sleep(1.2); rec(dict(label="init-tui",pane=pane(),claude_md=(WS/"CLAUDE.md").exists()))
tmux("send-keys","-l","/fewer-permission-prompts"); tmux("send-keys","Enter"); time.sleep(1.2); rec(dict(label="fewer",pane=pane()))
tmux("send-keys","-l","write the file"); tmux("send-keys","Enter"); time.sleep(3); rec(dict(label="approve-pane",pane=pane()))
tmux("send-keys","y"); time.sleep(2.5); rec(dict(label="approve-after",pane=pane(),file_exists=(WS/"approved.txt").exists(),content=(WS/"approved.txt").read_text() if (WS/"approved.txt").exists() else None))
tmux("kill-server",check=False); S.shutdown(); print("DONE")
