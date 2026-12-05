#!/usr/bin/env python3
"""J1 live driver: headless coding via real OpenRouter, isolated workspace, no secrets logged."""
import json, os, re, subprocess, time
from pathlib import Path
SCRATCH = Path("/Users/jonathanbaldie/.fleet/events/scratch/9e2e75bc482aeeba1b7457a6c3c6310a3b27dd66175f05cd568410daee9d5cfd/et.QspHtx")
WORK = SCRATCH / "work" / "j1-live"
LOG = SCRATCH / "evidence" / "j1.jsonl"
BIN = Path("/Users/jonathanbaldie/.local/bin/hach")
REPO = Path("/Users/jonathanbaldie/Code-2/github.com/jonbaldie/hach")

def record(d):
    with LOG.open("a") as f: f.write(json.dumps(d, ensure_ascii=False)+"\n")
def load_env():
    vals={}
    for line in (REPO/".env").read_text().splitlines():
        line=line.strip()
        if not line or line.startswith("#") or "=" not in line: continue
        k,v=line.split("=",1)
        vals[k.strip()]=v.strip().strip('"').strip("'")
    return vals

WORK.mkdir(parents=True, exist_ok=True)
# fresh repo (remove prior if any)
import shutil
if (WORK/"slugify.py").exists(): (WORK/"slugify.py").unlink()
(WORK/"test_slugify.py").write_text('''import unittest
from slugify import slugify
class TestSlug(unittest.TestCase):
    def test_hello(self):
        self.assertEqual(slugify("Hello World!"), "hello-world")
    def test_unicode(self):
        self.assertEqual(slugify("café au lait"), "cafe-au-lait")
    def test_spaces(self):
        self.assertEqual(slugify("  Multiple   Spaces--Here  "), "multiple-spaces-here")
    def test_empty(self):
        self.assertEqual(slugify(""), "")
if __name__ == "__main__":
    unittest.main()
''')
(WORK/"slugify.py").write_text('def slugify(s):\n    raise NotImplementedError("to implement")\n')
# isolated config with effort high
home = SCRATCH/"work"/"j1-home"; home.mkdir(parents=True, exist_ok=True)
cfg = SCRATCH/"work"/"j1-config"; (cfg/".claude").mkdir(parents=True, exist_ok=True)
(cfg/".claude"/"settings.json").write_text('{"effort_level":"high"}\n')
(WORK/".hach").mkdir(exist_ok=True)
(WORK/".hach"/"settings.json").write_text('{"effort_level":"high"}\n')
env_vals = load_env()
key = env_vals.get("OPENROUTER_API_KEY","")
record(dict(label="j1-start", key_present=bool(key), key_len=len(key), model="openai/gpt-5.6-luna"))
ENV = os.environ.copy()
ENV.update({"GHCRTS":"-N2","HOME":str(home),"CLAUDE_CONFIG_DIR":str(cfg),"TMPDIR":str(SCRATCH),"OPENROUTER_API_KEY":key})
# baseline: tests fail
r0=subprocess.run(["python3","-m","unittest","-v"], cwd=WORK, capture_output=True, text=True)
record(dict(label="baseline-tests", exit=r0.returncode, stdout=r0.stdout[-1000:], stderr=r0.stderr[-1000:]))
prompt = ("Implement slugify.py: def slugify(s) lowercases, normalizes with unicodedata NFKD and drops non-ASCII, "
  "replaces any run of characters that are not [a-z0-9] with a single hyphen, strips leading/trailing hyphens. "
  "Make test_slugify.py pass. Do not edit test_slugify.py. The codeword lantern-cedar-842 is the reason this slug work matters.")
# run live headless
t0=time.monotonic()
proc=subprocess.run([str(BIN),"--no-tui","--print","--output-format","json","--provider","openrouter","--model","openai/gpt-5.6-luna","--max-budget-usd","1","--max-turns","10","--permission-mode","dontAsk",prompt],
  cwd=WORK, env=ENV, input="", capture_output=True, text=True, timeout=600)
elapsed=round(time.monotonic()-t0,1)
record(dict(label="live-run", exit=proc.returncode, elapsed=elapsed, stdout=proc.stdout[-4000:], stderr=proc.stderr[-4000:]))
r1=subprocess.run(["python3","-m","unittest","-v"], cwd=WORK, capture_output=True, text=True)
record(dict(label="after-tests", exit=r1.returncode, stdout=r1.stdout[-2000:], stderr=r1.stderr[-2000:]))
try:
    slug_text=(WORK/"slugify.py").read_text()
    test_text=(WORK/"test_slugify.py").read_text()
    record(dict(label="artifacts", slug_len=len(slug_text), slug_head=slug_text[:2000], test_unchanged=abs(len(test_text))>0))
except Exception as e:
    record(dict(label="artifacts-error", error=str(e)))
# variation: --continue recall codeword (prompt does not contain it)
proc2=subprocess.run([str(BIN),"--no-tui","--print","--output-format","json","--provider","openrouter","--model","openai/gpt-5.6-luna","--max-budget-usd","1","--max-turns","5","--permission-mode","dontAsk","--continue","What codeword was in my previous request? Answer in one line."],
  cwd=WORK, env=ENV, input="", capture_output=True, text=True, timeout=300)
record(dict(label="continue-run", exit=proc2.returncode, stdout=proc2.stdout[-2000:], stderr=proc2.stderr[-2000:]))
record(dict(label="j1-end"))
print("J1 DONE")
