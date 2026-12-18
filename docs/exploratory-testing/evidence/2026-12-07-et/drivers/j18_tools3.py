#!/usr/bin/env python3
"""J18: Tasks lifecycle, AskUserQuestion headless, WebFetch, grep/binary, Monitor."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j18.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q18"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done18"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True); (ws/"bin.dat").write_bytes(b"\x00\x01\x02needle\x00\xff"); (ws/"big.txt").write_text("line\n"*50000)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,queue,timeout=60):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    try:
        p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,exit=p.returncode,stdout=p.stdout[:2000],stderr=p.stderr[:600],nreq=len(REQ)-b)
    except subprocess.TimeoutExpired:
        d=dict(label=label,timeout=True,nreq=len(REQ)-b)
    if len(REQ)>b+1: d["tool_result"]=REQ[b+1].get("messages",[{}])[-1]
    rec(d); print(label,d.get("exit"),"req",d.get("nreq"),repr(str(d.get("stdout"))[:120]),flush=True); return d
ws,env=fresh("j18-tasks")
run("taskcreate",ws,env,[tm([tc("c1","TaskCreate",{"subject":"my task"})]),an()])
run("tasklist",ws,env,[tm([tc("c1","TaskList",{})]),an()])
ws,env=fresh("j18-ask")
run("askuser",ws,env,[tm([tc("c1","AskUserQuestion",{"questions":[{"question":"pick one","options":[{"label":"A"},{"label":"B"}]}]})]),an()])
ws,env=fresh("j18-webfetch")
run("webfetch-local",ws,env,[tm([tc("c1","WebFetch",{"url":f"http://127.0.0.1:{S.server_port}/v1","prompt":"summarize"})]),an()],timeout=60)
ws,env=fresh("j18-grepbin")
run("grep-binary",ws,env,[tm([tc("c1","grep_search",{"pattern":"needle","path":"."})]),an()])
run("read-big",ws,env,[tm([tc("c1","read_file",{"path":"big.txt"})]),an()])
run("read-dir-as-file",ws,env,[tm([tc("c1","read_file",{"path":"bin.dat"})]),an()])
ws,env=fresh("j18-monitor")
run("monitor",ws,env,[tm([tc("c1","Monitor",{"command":"sleep 1","timeout":5})]),an()],timeout=40)
S.shutdown(); print("J18 DONE")
