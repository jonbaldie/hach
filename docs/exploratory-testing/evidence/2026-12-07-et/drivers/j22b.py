#!/usr/bin/env python3
"""J22: effort levels sent to provider, fallback model on error, provider env variants."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j22.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQ=[]; STATUS=[200]; MODELS_FAIL=set()
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQ.append(body)
        if body.get("model") in MODELS_FAIL:
            e=json.dumps({"error":{"message":"The model does not exist","code":"model_not_found"}}).encode(); self.send_response(404); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e); return
        p={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":"ok22"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
        e=json.dumps(p).encode(); self.send_response(STATUS[0]); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
S=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=S.serve_forever,daemon=True).start()
def fresh(name,settings=None,extra_env=None):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    if settings is not None: (ws/".hach").mkdir(exist_ok=True); (ws/".hach"/"settings.json").write_text(json.dumps(settings))
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_","ANTHROPIC_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None)
    if extra_env: env.update(extra_env)
    return ws,env
def run(label,ws,env,args):
    b=len(REQ); p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=60)
    reqs=REQ[b:]; d=dict(label=label,exit=p.returncode,stdout=p.stdout[:1200],stderr=p.stderr[:400],nreq=len(reqs),models=[r.get("model") for r in reqs],extras=[{k:r.get(k) for k in ("reasoning_effort","max_tokens","temperature")} for r in reqs])
    rec(d); print(label,p.returncode,"req",len(reqs),"models",d["models"],"extras",d["extras"],repr(p.stdout[:110]),flush=True)
BASE=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{S.server_port}/v1","--permission-mode","dontAsk","hi"]
for eff in ["low","medium","high","max","none","auto"]:
    ws,env=fresh(f"j22-eff-{eff}"); run(f"effort-{eff}",ws,env,BASE+["--model","fixture","--effort",eff])
# fallback: primary 404s, fallback_model set
ws,env=fresh("j22-fallback2",{"fallback_model":"backup-model"}); MODELS_FAIL.add("primary-model")
run("fallback-404",ws,env,BASE+["--model","primary-model"]); MODELS_FAIL.clear()
# no fallback: primary 404
ws,env=fresh("j22-nofallback2"); MODELS_FAIL.add("primary-model")
run("nofallback-404",ws,env,BASE+["--model","primary-model"]); MODELS_FAIL.clear()
# provider via env
ws,env=fresh("j22-envprov",extra_env={"HACH_PROVIDER":"openai-compatible","OPENAI_BASE_URL":f"http://127.0.0.1:{S.server_port}/v1","OPENAI_MODEL":"env-model-22"})
run("env-provider",ws,env,["-p","--output-format","json","--permission-mode","dontAsk","hi"])
# bogus provider
ws,env=fresh("j22-bogusprov"); run("bogus-provider",ws,env,BASE+["--model","fixture","--provider","bogus-provider-xyz"])
# unsupported provider+model combo from help? antropic key name
ws,env=fresh("j22-provider-list"); run("provider-help-list",ws,env,["--help"])
S.shutdown(); print("DONE")
