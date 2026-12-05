import json, os, subprocess, time, signal
from pathlib import Path
SCRATCH=Path("/Users/jonathanbaldie/.fleet/events/scratch/9e2e75bc482aeeba1b7457a6c3c6310a3b27dd66175f05cd568410daee9d5cfd/et.QspHtx")
LOG=SCRATCH/"evidence"/"j3.jsonl"
BIN=Path("/Users/jonathanbaldie/.local/bin/hach")
def record(d):
    with LOG.open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
ENV=os.environ.copy(); ENV["GHCRTS"]="-N2"; ENV["HOME"]=str(SCRATCH/"work"/"j3-home"); ENV["CLAUDE_CONFIG_DIR"]=str(SCRATCH/"work"/"j3-config")
ws=SCRATCH/"work"/"j3"/"repo space café"
# Control: pgrep before
before=subprocess.run(["pgrep","-f","sleep 47"], capture_output=True, text=True).stdout.strip().splitlines()
record(dict(label="sigterm47-before", pids=before))
proc=subprocess.Popen([str(BIN),"--exec","sleep 47"], cwd=ws, env=ENV, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
time.sleep(1.5)
during=subprocess.run(["pgrep","-f","sleep 47"], capture_output=True, text=True).stdout.strip().splitlines()
record(dict(label="sigterm47-during", pids=during))
t0=time.monotonic()
proc.send_signal(signal.SIGTERM)
try:
    out,err=proc.communicate(timeout=10)
    record(dict(label="sigterm47-result", exit=proc.returncode, elapsed=round(time.monotonic()-t0,2), stdout=out[:500], stderr=err[:500]))
except subprocess.TimeoutExpired:
    record(dict(label="sigterm47-result", timeout=True)); proc.kill(); proc.wait()
time.sleep(0.5)
after=subprocess.run(["pgrep","-f","sleep 47"], capture_output=True, text=True).stdout.strip().splitlines()
record(dict(label="sigterm47-after", pids=after, survived=len(after)>0))
# Valid-JSON invalid-Message corrupt check (retry after serverPort fix)
import http.server, threading
state={"requests":[]}
class H(http.server.BaseHTTPRequestHandler):
    def log_message(self,*a): pass
    def do_POST(self):
        state["requests"].append(json.loads(self.rfile.read(int(self.headers["Content-Length"]))))
        pay={"choices":[{"message":{"role":"assistant","content":"fixture response"}}],"usage":{"prompt_tokens":1,"completion_tokens":1,"total_tokens":2,"cost":0}}
        e=json.dumps(pay).encode(); self.send_response(200); self.send_header("Content-Type","application/json"); self.send_header("Content-Length",str(len(e))); self.end_headers(); self.wfile.write(e)
srv=http.server.ThreadingHTTPServer(("127.0.0.1",0),H); th=threading.Thread(target=srv.serve_forever,daemon=True); th.start()
args=["-p","--output-format","json","--provider","openai-compatible","--base-url",f"http://127.0.0.1:{srv.server_port}/v1","--model","fixture-model"]
w=SCRATCH/"work"/"j3"/"reliability"/"corrupt-validjson2"; w.mkdir(exist_ok=True)
r1=subprocess.run([str(BIN)]+args+["Remember code zz-111."], cwd=w, env=ENV, input="", capture_output=True, text=True, timeout=60)
record(dict(label="corrupt-validjson-create", exit=r1.returncode, stdout=r1.stdout[:500], stderr=r1.stderr[:500]))
tr=next((w/".agents/sessions").glob("*.jsonl"))
lines=tr.read_text().splitlines()
sel=next(i for i,l in enumerate(lines) if "zz-111" in l)
lines[sel]='{"foo":1}'
tr.write_text("\n".join(lines)+"\n")
before=len(state["requests"])
r2=subprocess.run([str(BIN)]+args+["--continue","Continue."], cwd=w, env=ENV, input="", capture_output=True, text=True, timeout=60)
record(dict(label="corrupt-validjson-continue", exit=r2.returncode, stdout=r2.stdout[:800], stderr=r2.stderr[:800], requests=len(state["requests"])-before, after=tr.read_text()))
srv.shutdown(); srv.server_close(); th.join(timeout=10)
print("sigterm+validjson done")
