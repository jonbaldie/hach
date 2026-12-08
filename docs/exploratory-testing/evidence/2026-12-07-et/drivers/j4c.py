#!/usr/bin/env python3
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j4.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok-answer"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2,"cost":0.5}}
        enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--model","fixture"]
def go(name,settings,extra=[]):
    ws=SCRATCH/"work"/f"j4c-{name}"; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True); (ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_text(settings)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
    b=len(REQ); p=subprocess.run([str(BIN)]+BASE+extra+["hello"],cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=30)
    d=dict(label=f"budget-{name}",exit=p.returncode,stdout=p.stdout[:1200],requests=len(REQ)-b); rec(d); print(name,p.returncode,"req",len(REQ)-b,repr(p.stdout[:160]),flush=True)
go("neg5",'{"max_budget_usd":-5}')
go("zero",'{"max_budget_usd":0}')
go("tiny",'{"max_budget_usd":0.0001}')
go("pos",'{"max_budget_usd":1}')
go("str",'{"max_budget_usd":"1.5"}')
go("autocompact-neg",'{"auto_compact_limit":"-5"}')
go("autocompact-bad",'{"auto_compact_limit":"bogus"}')
go("workdirs-missing",'{"working_directories":["/no/such/dir/xyz"]}')
go("workdirs-file",'{"working_directories":["/etc/hosts"]}')
# CLI --max-budget-usd 0 already known rejected; settings 0?
# also env OPENROUTER? skip
S.shutdown(); print("J4c DONE")
