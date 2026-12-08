#!/usr/bin/env python3
"""J5: hooks (pre_tool_use block/allow), /goal headless, --usage-log, --autocompact parsing."""
import json, os, subprocess, http.server, threading, tempfile, shutil, stat
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j5.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q-empty"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk"]
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name,settings=None,hookscript=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
    if hookscript:
        hs=ws/"hook.sh"; hs.write_text(hookscript); hs.chmod(0o755)
    if settings is not None:
        (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(settings)
    return ws,env
def run(label,ws,env,args,queue=None):
    if queue is not None: QUEUE.clear(); QUEUE.extend(queue)
    b=len(REQ)
    p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:3000],stderr=p.stderr[:1000],requests=REQ[b:]); rec(d); print(label,p.returncode,"req",len(REQ)-b,flush=True); return d
# hook: deny write_file via pre_tool_use exit 2? script prints JSON? First discover hook format from repo docs/tests
ws,env=fresh("j5-hookdeny",settings=json.dumps({"hooks":{"pre_tool_use":[{"command":"./hook.sh"}]}}),hookscript="#!/bin/sh\necho '{\"decision\":\"block\",\"reason\":\"hook says no\"}'\n")
run("hook-block-write",ws,env,BASE+["write"],[tm([tc("c1","write_file",{"path":"hooked.txt","content":"x"})]),an("after-hook")])
rec(dict(label="hook-file",exists=(ws/"hooked.txt").exists()))
# hook: allow (exit 0 no output)
ws,env=fresh("j5-hookallow",settings=json.dumps({"hooks":{"pre_tool_use":[{"command":"./hook.sh"}]}}),hookscript="#!/bin/sh\nexit 0\n")
run("hook-allow-write",ws,env,BASE+["write"],[tm([tc("c1","write_file",{"path":"hooked.txt","content":"x"})]),an("after-hook")])
rec(dict(label="hook-file2",exists=(ws/"hooked.txt").exists(),content=(ws/"hooked.txt").read_text() if (ws/"hooked.txt").exists() else None))
# hook: failing hook (exit 1, stderr)
ws,env=fresh("j5-hookfail",settings=json.dumps({"hooks":{"pre_tool_use":[{"command":"./hook.sh"}]}}),hookscript="#!/bin/sh\necho hook-boom >&2\nexit 1\n")
run("hook-fail-write",ws,env,BASE+["write"],[tm([tc("c1","write_file",{"path":"hooked.txt","content":"x"})]),an("after-hook")])
rec(dict(label="hook-file3",exists=(ws/"hooked.txt").exists()))
# hook: nonexistent command
ws,env=fresh("j5-hookmissing",settings=json.dumps({"hooks":{"pre_tool_use":[{"command":"./no-such-hook.sh"}]}}))
run("hook-missing-write",ws,env,BASE+["write"],[tm([tc("c1","write_file",{"path":"hooked.txt","content":"x"})]),an("after-hook")])
rec(dict(label="hook-file4",exists=(ws/"hooked.txt").exists()))
# /goal headless: goal met? fixture answers; goal judge is separate request? observe
ws,env=fresh("j5-goal")
run("goal-headless",ws,env,BASE+["/goal keep going until done"],[an("goal-answer-1"),an("goal-answer-2"),an("met")])
# /goal status query headless
ws,env=fresh("j5-goalstatus")
run("goal-status",ws,env,BASE+["/goal"],[an("status-answer")])
# usage-log
ws,env=fresh("j5-usage")
ul=ws/"usage.jsonl"
run("usage-log",ws,env,BASE+["--usage-log",str(ul),"hello"],[an("usage-ans")])
rec(dict(label="usage-file",exists=ul.exists(),content=ul.read_text()[:1000] if ul.exists() else None))
# autocompact parsing (agent run, should error fast on bad)
for v in ["150k","1.5k","0","-5","bogus","100000000000000000000","5m",""]:
    ws,env=fresh(f"j5-ac-{v or 'empty'}")
    run(f"autocompact-{v or 'empty'}",ws,env,BASE+["--autocompact",v,"hello"],[an("ac-ans")])
S.shutdown(); rec(dict(label="end")); print("J5 DONE")
