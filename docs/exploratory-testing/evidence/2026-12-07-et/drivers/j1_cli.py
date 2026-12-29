#!/usr/bin/env python3
"""J1 CLI probes: help/version/exec/args/settings/auth/goal - no LLM calls."""
import json, os, subprocess, time, hashlib
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207")
BIN=Path("/Users/jonathanbaldie/Code/pstack/.audit/hach-exploratory-20261207/tree/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.39.0/x/hach/build/hach/hach")
LOG=SCRATCH/"evidence"/"j1.jsonl"
def rec(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
ENV=os.environ.copy()
for k in list(ENV):
    if k.startswith(("HACH_","OPENAI_","OPENROUTER_","CLAUDE_")): ENV.pop(k,None)
ENV["GHCRTS"]="-N2"; ENV["HOME"]=str(SCRATCH/"work"/"home1"); ENV["CLAUDE_CONFIG_DIR"]=str(SCRATCH/"work"/"home1"/".claude")
(SCRATCH/"work"/"home1").mkdir(parents=True,exist_ok=True)
WS=SCRATCH/"work"/"ws1"; WS.mkdir(exist_ok=True)
(WS/"f.txt").write_text("hello\n")
def run(label,args,cwd=WS,timeout=30,env=None,input_data=""):
    cmd=[str(BIN)]+args; t0=time.monotonic()
    try:
        p=subprocess.run(cmd,cwd=cwd,env=env or ENV,input=input_data,capture_output=True,text=True,errors="replace",timeout=timeout)
        d=dict(label=label,args=args,exit=p.returncode,stdout=p.stdout[:4000],stderr=p.stderr[:4000],elapsed=round(time.monotonic()-t0,2))
    except subprocess.TimeoutExpired as e:
        d=dict(label=label,args=args,timeout=timeout,stdout=str(e.stdout)[:2000],stderr=str(e.stderr)[:2000])
    rec(d); print(label,d.get("exit"),d.get("elapsed"),flush=True); return d
rec(dict(label="start",binary=str(BIN),sha=hashlib.sha256(BIN.read_bytes()).hexdigest()))
run("help",["--help"]); run("help-h",["-h"]); run("version",["--version"]); run("version-v",["-v"])
run("noargs-tty?",[],timeout=5)  # non-tty stdin: expect #494 related - observe
run("exec-echo",["--exec","echo hi"]); run("exec-fail",["--exec","exit 3"]); run("exec-empty",["--exec",""])
run("exec-missing-arg",["--exec"]); run("exec-extra",["--exec","echo hi","extra-prompt"])
for v in ["0","-1","abc","604801","1.5","999999999999999999999999"]:
    run(f"exec-timeout-{v}",["--exec-timeout",v,"--exec","echo hi"])
run("exec-timeout-ok",["--exec-timeout","5","--exec","echo hi"])
run("bogus-flag",["--bogus-flag-xyz"]); run("bogus-flag-json",["-p","--output-format","json","--bogus-flag-xyz","hello"])
run("unknown-subgoal",["goal","bogus"]); run("goal-help",["goal","--help"]); run("goal-trust-help",["goal","trust","--help"])
run("auth-noargs",["auth"]); run("auth-bogus",["auth","bogus"]); run("auth-logout-noargs",["auth","logout"]); run("auth-logout-bogus",["auth","logout","bogus"])
run("auth-login-noargs",["auth","login"]); run("auth-models-noargs",["auth","models"]); run("auth-models-bogus",["auth","models","bogus"])
run("effort-bogus",["--effort","bogus","-p","hello"]); run("effort-max",["--effort","max","--exec","echo hi"])
run("maxturns-bogus",["--max-turns","abc","-p","hello"]); run("maxturns-neg",["--max-turns","-1","-p","hello"]); run("maxturns-zero",["--max-turns","0","-p","hello"])
run("budget-neg",["--max-budget-usd","-1","-p","hello"]); run("budget-abc",["--max-budget-usd","abc","-p","hello"])
run("output-format-bogus",["-p","--output-format","yaml","hello"]); run("output-format-json-no-print",["--output-format","json","--exec","echo hi"])
run("perm-bogus",["--permission-mode","bogus","-p","hello"])
run("provider-bogus",["--provider","bogus","-p","hello"])
run("baseurl-chatcompletions",["--provider","openai-compatible","--base-url","http://127.0.0.1:9/v1/chat/completions","--model","m","-p","hello"])
run("baseurl-creds",["--provider","openai-compatible","--base-url","http://user:pass@127.0.0.1:9/v1","--model","m","-p","hello"])
run("baseurl-query",["--provider","openai-compatible","--base-url","http://127.0.0.1:9/v1?x=1","--model","m","-p","hello"])
run("baseurl-fragment",["--provider","openai-compatible","--base-url","http://127.0.0.1:9/v1#frag","--model","m","-p","hello"])
run("baseurl-ftp",["--provider","openai-compatible","--base-url","ftp://127.0.0.1/v1","--model","m","-p","hello"])
run("baseurl-noscheme",["--provider","openai-compatible","--base-url","localhost:8080/v1","--model","m","-p","hello"])
run("continue-empty",["-p","--continue","hello"]); run("resume-empty",["-p","--resume","hello"])
run("session-id-random",["-p","--session-id","no-such-session-123","hello"])
run("session-id-empty",["-p","--session-id","","hello"])
run("add-dir-missing",["--add-dir","/no/such/dir/xyz","--exec","echo hi"])
run("add-dir-file",["--add-dir",str(WS/"f.txt"),"--exec","echo hi"])
run("init",["--init"]); rec(dict(label="init-file",exists=(WS/"CLAUDE.md").exists(),content=(WS/"CLAUDE.md").read_text()[:500] if (WS/"CLAUDE.md").exists() else None))
run("init-again",["--init"])
run("double-dash",["--","--help"]); run("double-dash-prompt",["-p","--","hello world"])
run("exec-plus-print",["--exec","echo hi","-p","hello"])
run("print-plus-exec-order",["-p","hello","--exec","echo hi"])
run("update-help",["update","--help"]); run("update-bogus",["update","bogus"])
rec(dict(label="end")); print("J1 DONE")
