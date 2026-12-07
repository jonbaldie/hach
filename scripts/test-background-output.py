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


def monitor(binary, command, report=''):
    with tempfile.TemporaryDirectory(prefix='hach-background-', dir=Path.cwd()) as tmp:
        root = Path(tmp)
        home = root / 'home'
        home.mkdir()
        (root / 'report.txt').write_text(report, encoding='utf-8')
        env = dict(PATH=os.environ['PATH'], HOME=str(home), CLAUDE_CONFIG_DIR=str(home),
                   XDG_CONFIG_HOME=str(home / 'config'), TMPDIR=tmp, GHCRTS='-N2', LC_ALL='C.UTF-8')
        with ThreadingHTTPServer(('127.0.0.1', 0), BackgroundEndpoint) as server:
            server.done_file = root / 'done'
            server.requests = []
            server.replies = [
                call('TaskCreate', 'report', name='Read report', command=f'{command} && sleep 0.2 && touch done'),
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
        header = 'Task bg-1 output:\n'
        assert output.startswith(header), 'Missing Monitor header'
        return output[len(header):]


def main(binary):
    notice = '[Earlier background output discarded]\n'
    cap = 24 * 1024
    newest = '\nNEWEST-REPORT-ENTRY!\n'
    report = 'OLDEST-REPORT-ENTRY\n' + '€' * 65536 + newest
    retained = monitor(binary, 'cat report.txt', report)
    expected = notice + '€' * ((cap - len(newest)) // 3) + newest

    split_streams = monitor(binary, r"printf '\342'; sleep 0.2; printf '\360' >&2; sleep 0.2; "
                                    r"printf '\202\254 stdout\n'; sleep 0.2; printf '\237\230\200 stderr\n' >&2")
    lines = [f'Report entry {n:03}\n' for n in range(1000)]
    fits = monitor(binary, 'cat report.txt', ''.join(lines[:999]))
    over = monitor(binary, 'cat report.txt', ''.join(lines))
    cases = [
        ('byte cap keeps a valid UTF-8 suffix and discard notice', retained == expected),
        ('split UTF-8 on stdout and stderr', sorted(split_streams.splitlines()) == ['€ stdout', '😀 stderr']),
        ('999 lines fit without a notice', fits == ''.join(lines[:999])),
        ('1000 lines keep the newest 998 and a notice', over == notice + ''.join(lines[-998:])),
    ]
    for name, passed in cases:
        print(f'{"PASS" if passed else "FAIL"} #511 {name}')
    return 0 if all(passed for _, passed in cases) else 1


if __name__ == '__main__':
    sys.exit(main(str(Path(sys.argv[1]).resolve())))
