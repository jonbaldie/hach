#!/usr/bin/env python3
"""J7: max-turns, budget mid-run, provider error shapes, skills expansion."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j7.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]; STATUS=[200]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        if STATUS[0]!=200:
            payload={"error":{"message":"fixture outage","code":STATUS[0]}}
        else:
            payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q-empty"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(STATUS[0]); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk"]
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10,"cost":0.3}}
def an(t,cost=0.3): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10,"cost":cost}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,queue=None):
    if queue is not None: QUEUE.clear(); QUEUE.extend(queue)
    b=len(REQ)
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=90)
        d=dict(label=label,exit=p.returncode,stdout=p.stdout[:3000],stderr=p.stderr[:1000],nreq=len(REQ)-b)
    except subprocess.TimeoutExpired: d=dict(label=label,timeout=True,nreq=len(REQ)-b)
    rec(d); print(label,d.get("exit"),"req",d.get("nreq"),repr(str(d.get("stdout"))[:150]),flush=True); return d
# max-turns 1 with tool loop
ws,env=fresh("j7-maxturns")
run("maxturns-1",ws,env,BASE+["--max-turns","1","loop"],[tm([tc("c1","read_file",{"path":"a.txt"})]),tm([tc("c2","read_file",{"path":"a.txt"})]),an("done")])
# budget mid-run: cost 0.3 per req, budget 0.5 -> second req should stop?
ws,env=fresh("j7-budgetmid")
run("budget-mid",ws,env,BASE+["--max-budget-usd","0.5","loop"],[tm([tc("c1","read_file",{"path":"a.txt"})]),an("done")])
# provider 500 then? single fail
ws,env=fresh("j7-500"); STATUS[0]=500
run("http-500",ws,env,BASE+["hello"]); STATUS[0]=200
# provider malformed JSON body
ws,env=fresh("j7-malformed")
class HB(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"])); enc=b"not json at all"
        self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S2=http.server.ThreadingHTTPServer(("127.0.0.1",0),HB); threading.Thread(target=S2.serve_forever,daemon=True).start()
p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S2.server_port}/v1","--model","fixture","hello"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
rec(dict(label="malformed-body",exit=p.returncode,stdout=p.stdout[:2000],stderr=p.stderr[:1000])); print("malformed",p.returncode,repr(p.stdout[:200]),flush=True); S2.shutdown()
# skills: valid + broken
ws,env=fresh("j7-skills")
sk=ws/".claude"/"skills"/"goodskill"; sk.mkdir(parents=True); (sk/"SKILL.md").write_text("---\nname: goodskill\ndescription: A good skill\n---\nSKILL-BODY-MARKER-777 with $ARGUMENTS\n")
bad=ws/".claude"/"skills"/"badskill"; bad.mkdir(parents=True); (bad/"SKILL.md").write_text("no frontmatter here\nBAD-SKILL-MARKER-888\n")
d=run("skill-invoke",ws,env,BASE+["/goodskill hello-args"],[an("skill-ans")])
if d.get("nreq"):
    # find request - need REQ slice; rerun capture: use last req
    last=REQ[-1]; rec(dict(label="skill-request-msgs",msgs=last.get("messages")))
ws,env=fresh("j7-skills-bad")
sk=ws/".claude"/"skills"/"badskill"; sk.mkdir(parents=True); (sk/"SKILL.md").write_text("no frontmatter here\nBAD-SKILL-MARKER-888\n")
d=run("skill-bad-invoke",ws,env,BASE+["/badskill hello-args"],[an("badskill-ans")])
if d.get("nreq"): rec(dict(label="skill-bad-request-msgs",msgs=REQ[-1].get("messages")))
S.shutdown(); rec(dict(label="end")); print("J7 DONE")
