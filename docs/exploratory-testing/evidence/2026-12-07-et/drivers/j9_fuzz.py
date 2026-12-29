#!/usr/bin/env python3
"""J9: argv fuzz - look for uncaught exceptions / hangs. Fixture present so agent paths don't need real API."""
import json, os, subprocess, http.server, threading, tempfile, shutil, itertools, random
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j9.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"fuzz-ok"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
WS=SCRATCH/"work"/"j9ws"; shutil.rmtree(WS,ignore_errors=True); WS.mkdir(parents=True); (WS/"f.txt").write_text("fuzz\n")
HOME=Path(tempfile.mkdtemp(prefix="hach-et-home-")); ENV=os.environ.copy()
for k in list(ENV):
    if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): ENV.pop(k,None)
ENV["GHCRTS"]="-N2"; ENV["HOME"]=str(HOME); ENV.pop("CLAUDE_CONFIG_DIR",None)
BASE=["--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture"]
flags=[[],["-p"],["--no-tui"],["--print"],["--slimline"],["--mouse"],["--no-mouse"],["--continue"],["--resume"],["--dangerously-skip-permissions"],["--permission-mode","plan"],["--permission-mode","auto"],["--effort","none"],["--effort","auto"],["--max-turns","1"],["--output-format","text"],["--output-format","json"],["--init"],["--exec","echo hi"],["-w"],["--unknown-x"],["--"],["--append-system-prompt","x"],["--add-dir","."],["--usage-log","/tmp/x.jsonl"],["--autocompact","10k"],["--session-id","abc"],["--exec-timeout","5"],["--base-url","http://127.0.0.1:9/v1"]]
prompts=[[],["hello"],["/goal"],["/help"],["--help"],["-h"],["/compact"],[""]]
combos=[]
for f in flags:
    for p in prompts:
        combos.append(f+p)
random.seed(7); random.shuffle(combos)
hits=[]
for i,args in enumerate(combos):
    # skip TUI-intent without -p/--no-tui and without --exec/--init/--help: those would start TUI on non-tty -> known #494, still record but timeout short
    try:
        proc=subprocess.run([str(BIN)]+BASE+args,cwd=WS,env=ENV,input="",capture_output=True,text=True,errors="replace",timeout=8)
        out=proc.stdout+proc.stderr; code=proc.returncode; to=False
    except subprocess.TimeoutExpired as e:
        out=str(e.stdout or "")+str(e.stderr or ""); code="TIMEOUT"; to=True
    if ("Uncaught" in out) or ("HasCallStack" in out) or ("backtrace" in out.lower()) or to:
        hits.append(dict(args=args,exit=code,snippet=out[:600]))
        rec(dict(label="hit",args=args,exit=code,snippet=out[:600]))
    if i%50==0: print(i,args,code,flush=True)
rec(dict(label="done",total=len(combos),hits=len(hits)))
print("HITS",len(hits))
for h in hits: print(h)
S.shutdown()
