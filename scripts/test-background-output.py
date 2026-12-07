#!/usr/bin/env python3
"""Check background output retention through TaskCreate and Monitor."""
import json
import os
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import time
from http.server import ThreadingHTTPServer

Endpoint = import_module('test-autocompact').Endpoint


def call(tool, call_id, **arguments):
    return ({'role': 'assistant', 'content': None, 'tool_calls': [
        {'id': call_id, 'type': 'function', 'function': {
            'name': tool, 'arguments': json.dumps(arguments)}}]}, None)


class BackgroundEndpoint(Endpoint):
    def do_POST(self):
        if len(self.server.requests) == 1:
            deadline = time.monotonic() + 3
            while not self.server.done_file.exists() and time.monotonic() < deadline:
                time.sleep(0.02)
            if not self.server.done_file.exists():
                self.send_error(500, 'Background report did not finish')
                return
        super().do_POST()


def main(binary):
    with tempfile.TemporaryDirectory(prefix='hach-background-', dir=Path.cwd()) as tmp:
        root = Path(tmp)
        home = root / 'home'
        home.mkdir()
        (root / 'report.txt').write_text('OLDEST-REPORT-ENTRY\n' + 'x' * (192 * 1024) + '\n'
                                        + 'NEWEST-REPORT-ENTRY\n', encoding='utf-8')
        env = dict(PATH=os.environ['PATH'], HOME=str(home), CLAUDE_CONFIG_DIR=str(home),
                   XDG_CONFIG_HOME=str(home / 'config'), TMPDIR=tmp, GHCRTS='-N2', LC_ALL='C.UTF-8')
        with ThreadingHTTPServer(('127.0.0.1', 0), BackgroundEndpoint) as server:
            server.done_file = root / 'done'
            server.requests = []
            server.replies = [
                call('TaskCreate', 'report', name='Read report', command='cat report.txt && sleep 0.2 && touch done'),
                call('Monitor', 'monitor', task_id='bg-1'),
                ({'role': 'assistant', 'content': 'Report checked.'}, None),
            ]
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                run = subprocess.run([binary, '-p', '--extended', '--provider', 'openai-compatible',
                                      '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                                      '--model', 'fixture', '--permission-mode', 'bypassPermissions',
                                      'Check the background report.'], cwd=root, env=env,
                                     capture_output=True, text=True, timeout=12)
            finally:
                server.shutdown()
                thread.join()
        assert run.returncode == 0 and run.stdout.strip() == 'Report checked.', 'Hach did not finish the report turn'
        assert len(server.requests) == 3, 'Expected TaskCreate, Monitor, and final reply'
        output, = [m['content'] for m in server.requests[-1]['messages']
                   if m['role'] == 'tool' and m['tool_call_id'] == 'monitor']
        size = len(output.encode('utf-8'))
        newest = 'NEWEST-REPORT-ENTRY' in output
        oldest = 'OLDEST-REPORT-ENTRY' in output
        truncated = '[Earlier background output discarded]' in output
        passed = newest and not oldest and truncated and size <= 24 * 1024 + 128
        print(f'{"PASS" if passed else "FAIL"} #511 Monitor bytes={size} newest={newest} oldest={oldest} truncated={truncated}')
        return 0 if passed else 1


if __name__ == '__main__':
    sys.exit(main(str(Path(sys.argv[1]).resolve())))
