#!/usr/bin/env python3
"""Timeouts likely mean TUI waiting (494) - check explicitly: which headless combos timeout?"""
import json, os, subprocess, http.server, threading, tempfile
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j9.jsonl"
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
WS=SCRATCH/"work"/"j9ws"
HOME=Path(tempfile.mkdtemp(prefix="hach-et-home-")); ENV=os.environ.copy()
for k in list(ENV):
    if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): ENV.pop(k,None)
ENV["GHCRTS"]="-N2"; ENV["HOME"]=str(HOME)
BASE=["--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture"]
for args in [["-p"],["--no-tui"],["-p","--output-format","json"],["--no-tui","--output-format","json"],["-p","--exec","echo hi"],["--exec","echo hi"]]:
    try:
        p=subprocess.run([str(BIN)]+BASE+args,cwd=WS,env=ENV,input="",capture_output=True,text=True,errors="replace",timeout=10)
        print(args,p.returncode,repr(p.stdout[:120]),flush=True)
    except subprocess.TimeoutExpired:
        print(args,"TIMEOUT",flush=True)
        with LOG.open("a") as f: f.write(json.dumps(dict(label="timeout",args=args))+"\n")
S.shutdown()
