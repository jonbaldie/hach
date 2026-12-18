#!/usr/bin/env python3
import json, os, subprocess, time, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j2.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"empty"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
srv=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=srv.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--model","fixture-model","--permission-mode","dontAsk"]
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,args,queue):
    QUEUE.clear(); QUEUE.extend(queue); b=len(REQ)
    p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:3000],requests=REQ[b:]); rec(d); print(label,p.returncode,flush=True); return d
ws,env=fresh("j2b-edit"); (ws/"a.txt").write_text("hello world\n")
run("edit-ok",ws,env,BASE+["edit"],[tm([tc("c1","replace_file_content",{"path":"a.txt","old_string":"world","replacement":"there"})]),an("edited")])
rec(dict(label="edit-file",content=(ws/"a.txt").read_text()))
ws,env=fresh("j2b-editmiss"); (ws/"a.txt").write_text("hello\n")
run("edit-nomatch",ws,env,BASE+["edit"],[tm([tc("c1","replace_file_content",{"path":"a.txt","old_string":"zzz","replacement":"y"})]),an("after")])
ws,env=fresh("j2b-bash"); (env:=env)
run("bash-ok",ws,env,BASE+["bash"],[tm([tc("c1","run_command",{"command":"echo bash-ok; exit 5"})]),an("bashdone")])
ws,env=fresh("j2b-bashfail")
run("bash-fail",ws,env,BASE+["bash"],[tm([tc("c1","run_command",{"command":"echo out; echo errtxt >&2; exit 3"})]),an("bashdone")])
ws,env=fresh("j2b-list"); (ws/"sub").mkdir(); (ws/"sub"/"x.txt").write_text("x"); (ws/"y.txt").write_text("y")
run("list-find",ws,env,BASE+["list"],[tm([tc("c1","list_dir",{"path":"."}),tc("c2","find_files",{"pattern":"*.txt"})]),an("listed")])
ws,env=fresh("j2b-greplit"); (ws/"g.txt").write_text("aaa bbb\nliteral ^a+$\n")
run("grep-literal",ws,env,BASE+["grep"],[tm([tc("c1","grep_search",{"pattern":"^a+$","path":"."})]),an("grepdone")])
ws,env=fresh("j2b-grepword"); (ws/"g.txt").write_text("aaa bbb\n")
run("grep-word",ws,env,BASE+["grep"],[tm([tc("c1","grep_search",{"pattern":"aaa","path":"."})]),an("grepdone")])
ws,env=fresh("j2b-write-sub")
run("write-subdir-missing",ws,env,BASE+["write"],[tm([tc("c1","write_file",{"path":"newdir/out.txt","content":"hi"})]),an("after")])
rec(dict(label="write-subdir-file",exists=(ws/"newdir"/"out.txt").exists()))
srv.shutdown(); srv.server_close(); print("J2b DONE")
