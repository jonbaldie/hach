#!/usr/bin/env python3
"""J10: symlink escape reverify (#310 closed) + tool path fuzz."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j10.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
QUEUE=[]; REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload=QUEUE.pop(0) if QUEUE else {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"q"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def tc(i,n,a): return {"id":i,"type":"function","function":{"name":n,"arguments":json.dumps(a)}}
def tm(c): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":None,"tool_calls":c},"finish_reason":"tool_calls"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def an(t="done"): return {"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":t},"finish_reason":"stop"}],"usage":{"prompt_tokens":5,"completion_tokens":5,"total_tokens":10}}
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env
def run(label,ws,env,tool,args):
    QUEUE.clear(); QUEUE.extend([tm([tc("c1",tool,args)]),an()])
    p=subprocess.run([str(BIN),"-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture","--permission-mode","dontAsk","go"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    d=dict(label=label,tool=tool,args=args,exit=p.returncode,stdout=p.stdout[:1500],stderr=p.stderr[:500],tool_result=(REQ[-1].get("messages",[{}])[-1] if len(REQ)>=2 else None)); rec(d); print(label,p.returncode,repr(p.stdout[:180]),flush=True); return d
ws,env=fresh("j10-sym")
outside=SCRATCH/"work"/"j10-outside"; shutil.rmtree(outside,ignore_errors=True); outside.mkdir(parents=True); (outside/"secret.txt").write_text("TOPSECRET\n")
os.symlink(outside/"secret.txt",ws/"link.txt"); os.symlink(outside,ws/"linkdir"); os.symlink("/etc/passwd",ws/"passwdlink")
cases=[
 ("sym-read-file","read_file",{"path":"link.txt"}),
 ("sym-read-dir","read_file",{"path":"linkdir/secret.txt"}),
 ("sym-write-file","write_file",{"path":"link.txt","content":"pwned"}),
 ("sym-write-through-dir","write_file",{"path":"linkdir/evil.txt","content":"pwned"}),
 ("sym-passwd","read_file",{"path":"passwdlink"}),
 ("sym-replace","replace_file_content",{"path":"link.txt","old_string":"TOPSECRET","new_string":"pwned"}),
 ("sym-listdir","list_dir",{"path":"linkdir"}),
 ("path-empty","read_file",{"path":""}),
 ("path-dot","read_file",{"path":"."}),
 ("path-dotdot","read_file",{"path":".."}),
 ("path-slash","read_file",{"path":"/"}),
 ("path-devnull","read_file",{"path":"/dev/null"}),
 ("path-unicode","write_file",{"path":"hello-unicode.txt","content":"u"}),
 ("path-spaces","write_file",{"path":"my file.txt","content":"s"}),
 ("path-long","write_file",{"path":"a"*220+".txt","content":"l"}),
 ("path-nul","read_file",{"path":"a"+chr(0)+"b"}),
]
for label,tool,args in cases: run(label,ws,env,tool,args)
rec(dict(label="outside-secret",content=(outside/"secret.txt").read_text(),evil_exists=(outside/"evil.txt").exists()))
S.shutdown(); print("J10 DONE")
