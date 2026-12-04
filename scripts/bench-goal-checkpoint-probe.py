#!/usr/bin/env python3
"""Build a separate hach with a worker acknowledgement timer for the tmux benchmark.

From the revision to measure, run under the same lock as the benchmark:
    python3 scripts/bench-goal-checkpoint-probe.py /tmp/hach-with-ack-timing

The copy includes local edits to tracked sources. The original checkout stays
available while Cabal builds the diagnostic executable in a temporary directory.
"""

from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def build(output):
    root = Path(subprocess.check_output(["git", "rev-parse", "--show-toplevel"], text=True).strip())
    files = subprocess.check_output(["git", "ls-files", "-z"], cwd=root).decode().split("\0")
    with tempfile.TemporaryDirectory(prefix="hach-ack-build-") as directory:
        checkout = Path(directory)
        for name in filter(None, files):
            source = root / name
            if source.is_file():
                target = checkout / name
                target.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(source, target)

        app = checkout / "src/Hach/TUI/App.hs"
        source = app.read_text()
        start = "          writeBChan rtEvents (EvWorker runId event)\n"
        stop = '              either (ioError . userError . ("Goal checkpoint failed: "'
        assert source.count(start) == source.count(stop) == 1, "checkpoint handshake has changed"
        source = source.replace(start, "          started <- getMonotonicTime\n" + start)
        app.write_text(source.replace(stop, '              acknowledged <- getMonotonicTime\n'
            '              appendFile ".checkpoint-ack-ms" (show ((acknowledged - started) * 1000) <> "\\n")\n'
            + stop))
        options = ["--enable-optimization=2", "exe:hach"]
        subprocess.run(["cabal", "build", "-j2", *options], cwd=checkout, check=True)
        binary = subprocess.check_output(["cabal", "list-bin", *options], cwd=checkout, text=True).strip()
        shutil.copy2(binary, output)


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("usage: bench-goal-checkpoint-probe.py OUTPUT_EXECUTABLE")
    build(sys.argv[1])
