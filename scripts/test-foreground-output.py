#!/usr/bin/env python3
"""Check bounded run_command capture and a closed --exec diagnostic pipe."""
import json
import os
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer

wire = import_module('test-autocompact')


def check(binary, root):
    env = dict(PATH=os.environ['PATH'], HOME=str(root), CLAUDE_CONFIG_DIR=str(root),
               XDG_CONFIG_HOME=str(root / 'config'), TMPDIR=str(root), GHCRTS='-N2', LC_ALL='C.UTF-8')
    report = (b'REPORT-START\n' + (b'a' * 59 + b'\n') * 3400 + b'OMITTED-MIDDLE\n'
              + (b'z' * 59 + b'\n') * 7500 + b'REPORT-END\n')
    (root / 'report.txt').write_bytes(report)
    with ThreadingHTTPServer(('127.0.0.1', 0), wire.Endpoint) as server:
        server.requests = []
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': [
            {'id': 'report', 'type': 'function', 'function': {'name': 'run_command', 'arguments': json.dumps({
                'command': 'cat report.txt; printf "report warning\\n" >&2; exit 4'})}}]}, None),
            wire.answer('Report checked.')]
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            run = subprocess.run([binary, '-p', '--extended', '--provider', 'openai-compatible',
                                  '--base-url', f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture',
                                  '--permission-mode', 'bypassPermissions', 'Read the report.'],
                                 cwd=root, env=env, capture_output=True, text=True, timeout=10)
        finally:
            server.shutdown()
            thread.join()
    assert (run.returncode, run.stdout.strip(), len(server.requests)) == (0, 'Report checked.', 2)
    output = wire.matched_tools(server.requests[-1]['messages'])['report']
    discarded = len(report) - 512 * 1024
    notice = f'Output capture limit reached: discarded {discarded} bytes from STDOUT'
    assert notice in output and 'Exit Code: 4' in output, 'Missing truncation notice or exit status'
    path, = [line.split(': ', 1)[1] for line in output.splitlines() if line.startswith('Captured output saved to: ')]
    assert 'Full output saved to:' not in output
    saved = Path(path).read_bytes()
    assert len(saved) < len(report) and b'OMITTED-MIDDLE' not in saved
    for marker in (b'REPORT-START', b'REPORT-END', b'report warning'):
        assert marker in saved
    print(f'PASS: run_command retained bounded head and tail; discarded {discarded} bytes')

    with subprocess.Popen([binary, '--exec-timeout=1', '--exec', 'sleep 3'], cwd=root,
                          env=env, stderr=subprocess.PIPE) as proc:
        proc.stderr.close()
        try:
            assert proc.wait(timeout=6) == 1, '--exec should return failure with no stderr reader'
        finally:
            if proc.poll() is None:
                proc.terminate()
    print('PASS: --exec timeout returns status 1 even with no stderr reader')


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-foreground-', dir=Path.cwd()) as tmp:
        check(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
