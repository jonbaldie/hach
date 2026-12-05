import importlib, json, tempfile
from pathlib import Path
import sys
sys.path.insert(0, "/Users/jonathanbaldie/Code-2/github.com/jonbaldie/hach/scripts")
scroll=importlib.import_module("repro-tui-scroll")
SCRATCH=Path("/Users/jonathanbaldie/.fleet/events/scratch/9e2e75bc482aeeba1b7457a6c3c6310a3b27dd66175f05cd568410daee9d5cfd/et.QspHtx")
BIN="/Users/jonathanbaldie/.local/bin/hach"
def record(d):
    with (SCRATCH/"evidence"/"j2.jsonl").open("a") as f: f.write(json.dumps(d,ensure_ascii=False)+"\n")
with scroll.fixture() as server:
    server.turns["quit check"]=scroll.Turn("QUIT-ANSWER")
    with tempfile.TemporaryDirectory(prefix="hach-j2tmux-", dir=str(SCRATCH/"work")) as td:
        t=scroll.Terminal(BIN, Path(td), server.url, "quit3")
        with t.open("quit check"):
            t.wait(lambda p: "QUIT-ANSWER" in p.text and "ready" in p.text, "ready")
            record(dict(label="q3-ready"))
            t.submit("/quit")
            # wait for dead like Terminal.quit does
            try:
                t.wait(lambda p: t.tmux("display-message","-p","#{pane_dead}").strip()=="1", "exit")
                record(dict(label="q3-exit", method="/quit", dead="1"))
            except Exception as e:
                record(dict(label="q3-exit", method="/quit", timeout=True))
                # also try /exit? pane still open; try Ctrl-Q as control
                t.key("C-q")
                try:
                    t.wait(lambda p: t.tmux("display-message","-p","#{pane_dead}").strip()=="1", "exit2")
                    record(dict(label="q3-exit", method="C-q-after", dead="1"))
                except Exception as e2:
                    record(dict(label="q3-exit", method="C-q-after", timeout=True))
print("q3 done")
