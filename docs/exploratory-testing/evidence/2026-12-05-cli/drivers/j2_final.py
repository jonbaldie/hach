#!/usr/bin/env python3
"""J2 final: delta-aware PTY waits, help overlay closed explicitly, regression-correct replies."""
import fcntl, importlib.util, json, os, pty, select, struct, subprocess, tempfile, termios, threading, time
from http.server import ThreadingHTTPServer
from pathlib import Path
from contextlib import contextmanager
SCRATCH = Path("/Users/jonathanbaldie/.fleet/events/scratch/9e2e75bc482aeeba1b7457a6c3c6310a3b27dd66175f05cd568410daee9d5cfd/et.QspHtx")
LOG = SCRATCH / "evidence" / "j2.jsonl"
BIN = Path("/Users/jonathanbaldie/.local/bin/hach")
spec = importlib.util.spec_from_file_location("wire", Path("/Users/jonathanbaldie/Code-2/github.com/jonbaldie/hach/scripts/test-autocompact.py"))
wire = importlib.util.module_from_spec(spec); spec.loader.exec_module(wire)
def record(d):
    with LOG.open("a") as f: f.write(json.dumps(d, ensure_ascii=False)+"\n")
class Endpoint(wire.Endpoint):
    def do_GET(self):
        self.send_response(200); self.send_header("Content-Length","11"); self.end_headers(); self.wfile.write(b'{"data":[]}')
@contextmanager
def tui(root, replies, extra_args=None, initial="check the files"):
    extra_args = extra_args or []
    with ThreadingHTTPServer(("127.0.0.1",0), Endpoint) as server:
        server.requests, server.replies = [], replies[:]
        thread = threading.Thread(target=server.serve_forever, daemon=True); thread.start()
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH",40,130,0,0))
        env = dict(PATH=os.environ["PATH"], HOME=str(root), CLAUDE_CONFIG_DIR=str(root), TERM="xterm-256color", GHCRTS="-N2", LC_ALL="C.UTF-8", TMPDIR=str(SCRATCH))
        cmd = [str(BIN), "--provider","openai-compatible","--model","fixture","--base-url", f"http://127.0.0.1:{server.server_port}/v1", "--permission-mode","dontAsk", *extra_args, initial]
        proc = subprocess.Popen(cmd, cwd=root, env=env, stdin=slave, stdout=slave, stderr=slave, start_new_session=True)
        screen = bytearray()
        def wait(text, mark, timeout=20):
            deadline=time.monotonic()+timeout
            while text not in screen[mark:]:
                if time.monotonic()>deadline or proc.poll() is not None:
                    record(dict(label="wait-timeout", want=text.decode(errors="replace"), tail=bytes(screen[mark:][-6000:]).decode(errors="replace"), code=proc.poll()))
                    raise AssertionError(f"timeout waiting {text!r}")
                if select.select([master],[],[],0.2)[0]:
                    screen.extend(os.read(master,65536))
            return bytes(screen)
        def submit(data, expect, timeout=20):
            mark=len(screen)
            os.write(master, data+b"\r")
            wait(expect, mark, timeout)
            record(dict(label="submit", sent=data.decode(), expect=expect.decode(errors="replace"), tail=bytes(screen[mark:][-6000:]).decode(errors="replace")))
            return bytes(screen)
        def key(data, expect, timeout=20):
            mark=len(screen)
            os.write(master, data)
            wait(expect, mark, timeout)
            record(dict(label="key", sent=repr(data), expect=expect.decode(errors="replace"), tail=bytes(screen[mark:][-6000:]).decode(errors="replace")))
            return bytes(screen)
        try: yield wait, submit, key, server.requests, proc
        finally:
            if proc.poll() is None: proc.kill(); proc.wait(timeout=5)
            record(dict(label="session-end", code=proc.poll()))
        os.close(slave); os.close(master); server.shutdown(); server.server_close(); thread.join(timeout=5)
record(dict(label="j2-final-start"))
# Case A
with tempfile.TemporaryDirectory(prefix="hach-j2-", dir=str(SCRATCH/"work")) as td:
    root=Path(td)
    subprocess.run(["git","init","-q"], cwd=root, capture_output=True)
    subprocess.run(["git","-c","user.name=X","-c","user.email=x@example.invalid","add","-A"], cwd=root, capture_output=True)
    (root/"tracked.txt").write_text("before\n")
    subprocess.run(["git","add","tracked.txt"], cwd=root, capture_output=True)
    (root/"tracked.txt").write_text("after-edit\n")
    record(dict(label="setup", git_status=subprocess.run(["git","status","--short"], cwd=root, capture_output=True, text=True).stdout))
    # initial prompt consumes ONE answer; second prompt consumes TWO
    replies=[wire.answer("TUI-ANSWER-ONE"), wire.answer("TUI-ANSWER-TWO")]
    try:
        with tui(root, replies) as (wait, submit, key, requests, proc):
            # initial answer check with mark 0
            wait(b"TUI-ANSWER-ONE", 0)
            record(dict(label="initial-answer-ok"))
            submit(b"/status", b"Status:")
            submit(b"/cost", b"Session Cumulative")
            submit(b"/help", b"Agent Keyboard Guide")
            key(b"\x1b", b"Type a task prompt")
            submit(b"/diff", b"after-edit")
            submit(b"/model", b"fixture")
            submit(b"answer two please", b"TUI-ANSWER-TWO")
            record(dict(label="requests", count=len(requests)))
    except Exception as e:
        record(dict(label="caseA-error", error=str(e)[:2000])); print("Case A ERROR", e, flush=True)
# Case B: tool batch + BATCH-DONE + FOLLOWUP
with tempfile.TemporaryDirectory(prefix="hach-j2b-", dir=str(SCRATCH/"work")) as td:
    root=Path(td); (root/"sample.txt").write_text("file contents")
    ids=[f"read-{i}" for i in range(2)]
    replies=[wire.calls(*ids), wire.answer("BATCH-DONE"), wire.answer("FOLLOWUP-OK")]
    try:
        with tui(root, replies, extra_args=["--slimline"]) as (wait, submit, key, requests, proc):
            wait(b"BATCH-DONE", 0)
            record(dict(label="batch-done-ok", requests=len(requests)))
            submit(b"/cost", b"Session Cumulative")
            submit(b"/compact", b"compacted")
            submit(b"follow up", b"FOLLOWUP-OK")
            last=requests[-1]["messages"] if requests else []
            record(dict(label="compact-small", requests=len(requests), last_roles=[m["role"] for m in last], last_contents=[str(m.get("content",""))[:80] for m in last[-3:]]))
    except Exception as e:
        record(dict(label="caseB-error", error=str(e)[:2000])); print("Case B ERROR", e, flush=True)
record(dict(label="j2-end"))
print("J2 FINAL DONE")
