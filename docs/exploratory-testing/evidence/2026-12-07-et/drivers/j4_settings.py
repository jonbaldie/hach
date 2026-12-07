#!/usr/bin/env python3
"""J4: settings validation + precedence + .env. Uses --exec where possible (no provider needed for startup validation?) and fixture for precedence."""
import json, os, subprocess, http.server, threading, tempfile, shutil
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j4.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
REQS={"a":[],"b":[]}
def mk(name):
    class H(http.server.BaseHTTPRequestHandler):
        def log_message(self,*a): pass
        def do_POST(self):
            body=json.loads(self.rfile.read(int(self.headers["Content-Length"]))); REQS[name].append(body)
            payload={"id":"x","choices":[{"index":0,"message":{"role":"assistant","content":f"from-{name}"},"finish_reason":"stop"}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2}}
            enc=json.dumps(payload).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(enc))); self.end_headers(); self.wfile.write(enc)
    s=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); threading.Thread(target=s.serve_forever,daemon=True).start(); return s
SA=mk("a"); SB=mk("b")
def fresh(name):
    ws=SCRATCH/"work"/name; shutil.rmtree(ws,ignore_errors=True); ws.mkdir(parents=True)
    home=Path(tempfile.mkdtemp(prefix="hach-et-home-")); env=os.environ.copy()
    for k in list(env):
        if k.startswith(("HACH_","OPENAI_","OPENROUTER_")): env.pop(k,None)
    env["GHCRTS"]="-N2"; env["HOME"]=str(home); env.pop("CLAUDE_CONFIG_DIR",None); return ws,env,home
def run(label,ws,env,args,timeout=30):
    try:
        p=subprocess.run([str(BIN)]+args,cwd=ws,env=env,input="",capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:2500],stderr=p.stderr[:1500])
    except subprocess.TimeoutExpired: d=dict(label=label,args=args,timeout=True)
    rec(d); print(label,d.get("exit"),flush=True); return d
UA=f"http://127.0.0.1:{SA.server_port}/v1"; UB=f"http://127.0.0.1:{SB.server_port}/v1"
# Settings validation via --exec (settings load happens before exec? observe)
cases={
 "bad-json": "{not json",
 "unknown-field": '{"bogus_field_xyz": 123}',
 "bad-effort": '{"effort_level": "bogus"}',
 "bad-model-type": '{"model": 123}',
 "bad-perm-mode": '{"permission_mode": "bogus"}',
 "bad-hooks-string": '{"hooks": "nonsense"}',
 "bad-hooks-array": '{"hooks": [["pre_tool_use", "nonsense"]]}',
 "bad-rules": '{"permission_rules": "nonsense"}',
 "bad-rules-item": '{"permission_rules": ["nonsense"]}',
 "bad-budget": '{"max_budget_usd": "abc"}',
 "bad-budget-neg": '{"max_budget_usd": -5}',
 "bad-workingdirs": '{"working_directories": "nonsense"}',
 "bad-workingdirs-missing": '{"working_directories": ["/no/such/dir/xyz"]}',
 "empty-object": '{}',
 "null": 'null',
 "array": '[]',
 "string": '"hello"',
}
for name,content in cases.items():
    ws,env,home=fresh(f"j4-{name}"); (ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_text(content)
    run(f"settings-{name}-exec",ws,env,["--exec","echo settings-ok"])
# precedence: flag vs env vs .env vs settings for base-url/provider/model
ws,env,home=fresh("j4-prec")
(ws/".hach").mkdir(); (ws/".hach"/"settings.json").write_text(json.dumps({"llm_provider":"openai-compatible","llm_base_url":UA,"model":"settings-model"}))
(ws/".env").write_text(f"# comment\nOPENAI_BASE_URL={UB}\n")
env["HACH_PROVIDER"]="openai-compatible"; env["OPENAI_BASE_URL"]=UB; env["OPENAI_MODEL"]="env-model"
run("prec-all",ws,env,["-p","--output-format","json","--provider","openai-compatible","--base-url",UA,"--model","flag-model","hello"])
rec(dict(label="prec-all-hits",a=len(REQS["a"]),b=len(REQS["b"])))
# flag only vs env+.env+settings
REQS["a"].clear(); REQS["b"].clear()
run("prec-env",ws,env,["-p","--output-format","json","hello"])
rec(dict(label="prec-env-hits",a=len(REQS["a"]),b=len(REQS["b"]),a_models=[r.get("model") for r in REQS["a"]],b_models=[r.get("model") for r in REQS["b"]]))
# remove env, .env should beat settings
REQS["a"].clear(); REQS["b"].clear(); env2=dict(env); env2.pop("OPENAI_BASE_URL"); env2.pop("OPENAI_MODEL")
run("prec-dotenv",ws,env2,["-p","--output-format","json","hello"])
rec(dict(label="prec-dotenv-hits",a=len(REQS["a"]),b=len(REQS["b"]),a_models=[r.get("model") for r in REQS["a"]],b_models=[r.get("model") for r in REQS["b"]]))
# remove .env, settings wins
REQS["a"].clear(); REQS["b"].clear(); (ws/".env").unlink()
run("prec-settings",ws,env2,["-p","--output-format","json","hello"])
rec(dict(label="prec-settings-hits",a=len(REQS["a"]),b=len(REQS["b"]),a_models=[r.get("model") for r in REQS["a"]],b_models=[r.get("model") for r in REQS["b"]]))
rec(dict(label="end")); SA.shutdown(); SB.shutdown(); print("J4 DONE")
