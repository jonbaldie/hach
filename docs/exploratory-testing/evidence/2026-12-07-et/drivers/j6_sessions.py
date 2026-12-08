#!/usr/bin/env python3
"""J6: session corrupt variants + worktree edges + skills + prompt edges."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j6.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok-answer"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture"]
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env,home
def run(label,ws,env,args,timeout=40):
    b=len(REQ)
    p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
    d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:2000],stderr=p.stderr[:800],nreq=len(REQ)-b); rec(d); print(label,p.returncode,"req",len(REQ)-b,repr(p.stdout[:130]),flush=True); return d
def make_session(ws,env,marker="marker-xyz-123"):
    run("mk",ws,env,BASE+[f"Remember {marker}"])
    files=list((Path(env["HOME"])/".hach"/"sessions").rglob("*.jsonl"))
    return files[0] if files else None
# corrupt variants
variants={
 "empty-file": lambda p: p.write_text(""),
 "only-newline": lambda p: p.write_text("\n"),
 "valid-json-wrong-type": lambda p: p.write_text('{"foo": 1}\n'),
 "truncated-json": lambda p: p.read_text() and p.write_text(p.read_text()[:50]),
 "garbage-line": lambda p: p.write_text("not json at all\n"),
 "null-line": lambda p: p.write_text("null\n"),
}
for name,fn in variants.items():
    ws,env,home=fresh(f"j6-{name}"); f=make_session(ws,env)
    if f: before=f.read_bytes(); fn(f); after=f.read_bytes()
    run(f"corrupt-{name}-continue",ws,env,BASE+["--continue","hello again"])
    rec(dict(label=f"corrupt-{name}-preserved",preserved=(f.read_bytes()==after) if f else None))
# worktree edges
ws,env,home=fresh("j6-wt"); subprocess.run(["git","init","-q"],cwd=ws); (ws/"a.txt").write_text("a\n"); subprocess.run(["git","add","a.txt"],cwd=ws); subprocess.run(["git","-c","user.name=t","-c","user.email=t@t","commit","-qm","init"],cwd=ws)
for wname in ["feat-1","Feat_1","a b","-dash",".dot","a/b","..","x.lock",""]:
    run(f"wt-{wname or 'empty'}",ws,env,["-w",wname,"--exec","pwd"])
run("wt-list",ws,env,["git","worktree","list"],)
# prompt edges
for label,prompt in [("dash-prompt","-starts-with-dash"),("unicode","héllo wörld 🍀"),("long","x"*5000),("newline","line1\nline2"),("slash-goal-status2","/goal")]:
    ws,env,home=fresh(f"j6-p-{label}")
    run(f"prompt-{label}",ws,env,BASE+["--",prompt] if prompt.startswith("-") else BASE+[prompt])
# empty/whitespace prompt with -p
ws,env,home=fresh("j6-empty-prompt")
run("empty-prompt",ws,env,BASE+[""])
run("ws-prompt",ws,env,BASE+["   "])
S.shutdown(); rec(dict(label="end")); print("J6 DONE")
