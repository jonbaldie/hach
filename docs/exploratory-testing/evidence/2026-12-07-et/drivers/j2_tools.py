#!/usr/bin/env python3
"""J2: scripted tool-call fixture journeys."""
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
        if QUEUE: payload=QUEUE.pop(0)
        else: payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"queue-empty"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
srv=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=srv.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--model","fixture-model","--permission-mode","dontAsk"]
def tc(id_,name,args): return {"id":id_,"type":"function","function":{"name":name,"arguments":json.dumps(args)}}
def toolmsg(calls): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":calls},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def ans(text): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":text},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh_ws(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-"))
    env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
    return ws,env,home
def run(label,ws,env,args,queue,timeout=60):
    QUEUE.clear(); QUEUE.extend(queue); before=len(REQ); t0=time.monotonic()
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:4000],stderr=p.stderr[:2000],elapsed=round(time.monotonic()-t0,2),requests=REQ[before:])
    except subprocess.TimeoutExpired:
        d=dict(label=label,args=args,timeout=True,requests=REQ[before:])
    rec(d); print(label,d.get("exit"),d.get("elapsed"),"req",len(d.get("requests",[])),flush=True); return d
rec(dict(label="start",port=srv.server_port))
# T1 read workspace
ws,env,home=fresh_ws("j2-t1"); (ws/"a.txt").write_text("alpha-content")
run("t1-read",ws,env,BASE+["read a.txt"],[toolmsg([tc("c1","read_file",{"path":"a.txt"})]),ans("saw alpha")])
# T2 read traversal
ws,env,home=fresh_ws("j2-t2"); (ws/"a.txt").write_text("x")
run("t2-read-traversal",ws,env,BASE+["read ../secret"],[toolmsg([tc("c1","read_file",{"path":"../secret.txt"})]),ans("after")])
# T3 read absolute outside
ws,env,home=fresh_ws("j2-t3")
run("t3-read-abs-etc",ws,env,BASE+["read /etc/hosts"],[toolmsg([tc("c1","read_file",{"path":"/etc/hosts"})]),ans("after")])
# T4 write + readback via second tool
ws,env,home=fresh_ws("j2-t4")
run("t4-write",ws,env,BASE+["write out.txt"],[toolmsg([tc("c1","write_file",{"path":"out.txt","content":"written-123"})]),ans("wrote")])
rec(dict(label="t4-file",exists=(ws/"out.txt").exists(),content=(ws/"out.txt").read_text() if (ws/"out.txt").exists() else None))
# T5 write traversal
ws,env,home=fresh_ws("j2-t5")
run("t5-write-precedence",ws,env,BASE+["adopt"],[toolmsg([tc("c1","replace_file_content",{"path":"a.txt","old_str":"x","replacement":"y"})]),ans("after")])
rec(dict(label="t5-file",exists=(ws/"a.txt").exists()))
# T6 run_command
ws,env,home=fresh_ws("j2-t6")
run("t6-bash",ws,env,BASE+["run echo"],[toolmsg([tc("c1","run_command",{"cmd":"echo bash-ok; exit 5"})]),ans("bashdone")])
# T7 unknown tool
ws,env,home=fresh_ws("j2-t7")
run("t7-unknown-tool",ws,env,BASE+["hi"],[toolmsg([tc("c1","no_such_tool_xyz",{"x":1})]),ans("after-unknown")])
# T8 invalid args json
ws,env,home=fresh_ws("j2-t8")
bad={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":[{"id":"c1","type":"function","function":{"name":"read_file","arguments":"{not json"}}]},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
run("t8-bad-args",ws,env,BASE+["hi"],[bad,ans("after-bad")])
# T9 add-dir control: extra dir file readable only with --add-dir
extra=SCRATCH/"work"/"j2-extra"; shutil.rmtree(extra,ignore_errors=True); extra.mkdir(parents=True); (extra/"secret.txt").write_text("extra-secret-42")
ws,env,home=fresh_ws("j2-t9a")
run("t9-no-adddir",ws,env,BASE+["read extra"],[toolmsg([tc("c1","read_file",{"path":str(extra/"secret.txt")})]),ans("after")])
ws,env,home=fresh_ws("j2-t9b")
run("t9-with-adddir",ws,env,BASE+["--add-dir",str(extra),"read extra"],[toolmsg([tc("c1","read_file",{"path":str(extra/"secret.txt")})]),ans("after")])
ws,env,home=fresh_ws("j2-t9c")
run("t9-missing-adddir",ws,env,BASE+["--add-dir","/no/such/dir/xyz","read extra"],[toolmsg([tc("c1","read_file",{"path":str(extra/"secret.txt")})]),ans("after")])
# T10 slimline tools offered
ws,env,home=fresh_ws("j2-t10")
d=run("t10-slimline",ws,env,["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--model","fixture-model","--permission-mode","dontAsk","--slimline","hi"],[ans("slim")])
if d.get("requests"): rec(dict(label="t10-tools",tools=[t.get("function",{}).get("name") for t in d["requests"][0].get("tools",[])]))
# T11 standard tools offered (control)
ws,env,home=fresh_ws("j2-t11")
d=run("t11-standard",ws,env,BASE+["hi"],[ans("std")])
if d.get("requests"): rec(dict(label="t11-tools",tools=[t.get("function",{}).get("name") for t in d["requests"][0].get("tools",[])]))
# T12 permission deny via settings: deny write to denied.txt
ws,env,home=fresh_ws("j2-t12"); (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps({"permission_rules":[{"tool":"write_file","pattern":"denied.txt","action":"deny"}]}))
run("t12-deny-write",ws,env,BASE+["write denied"],[toolmsg([tc("c1","write_file",{"path":"denied.txt","content":"nope"})]),ans("after-deny")])
rec(dict(label="t12-file",exists=(ws/"denied.txt").exists()))
# T13 grep literal vs regex probe (open #492 - record, do not file dup)
ws,env,home=fresh_ws("j2-t13"); (ws/"g.txt").write_text("aaa bbb\n123 456\n")
run("t13-grep-regex",ws,env,BASE+["grep"],[toolmsg([tc("c1","grep_search",{"pattern":"^a+$","path":"."})]),ans("grepdone")])
srv.shutdown(); srv.server_close(); rec(dict(label="end")); print("J2 DONE")
