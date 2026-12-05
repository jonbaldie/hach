"""Fail a real goal checkpoint; further inference must stop, not outrun the disk."""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


def replay(binary, home):
    workspace = home / 'workspace'
    workspace.mkdir()
    sessions = home / '.hach' / 'sessions'
    calls = []
    permissions = []
    receipt = 'Receipt F19'

    class Endpoint(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_POST(self):
            request = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
            calls.append(request)
            if len(calls) == 2:
                transcript, = sessions.glob('*/*.jsonl')
                meta, = sessions.glob('*/*.meta.json')
                for path in [transcript, meta, transcript.parent]:
                    permissions.append((path, path.stat().st_mode))
                    path.chmod(0o500 if path.is_dir() else 0o400)
            replies = [receipt, '{"ok":false,"reason":"stamp missing"}', 'Stamped', '{"ok":true}']
            if len(calls) > len(replies):
                self.send_error(400, 'unexpected request')
                return
            body = json.dumps({'choices': [{'message': {'role': 'assistant', 'content': replies[len(calls)-1]},
                                            'finish_reason': 'stop'}]}).encode()
            self.send_response(200)
            self.send_header('Content-Length', str(len(body)))
            self.end_headers()
            self.wfile.write(body)

    with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        listener = threading.Thread(target=server.serve_forever)
        listener.start()
        try:
            cmd = [binary, '--print', '--provider', 'openai-compatible', '--base-url',
                   f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture']
            env = dict(PATH=os.environ['PATH'], HOME=str(home), GHCRTS='-N2', LC_ALL='C')
            def run(*args):
                return subprocess.run(cmd + list(args), cwd=workspace, env=env,
                                      capture_output=True, encoding='utf-8', timeout=15)
            try:
                result = run('/goal stamp a receipt')
            finally:
                for path, mode in reversed(permissions):
                    path.chmod(mode)
            print(f'read-only checkpoint: requests={len(calls)}, exit={result.returncode}, '
                  f'reported achievement={"Goal achieved" in result.stderr}')
            assert len(calls) == 2 and result.returncode != 0
            assert 'Goal achieved' not in result.stderr and 'permission denied' in (result.stderr + result.stdout).lower()
            status = run('--continue', '/goal')
            assert status.returncode == 0 and 'Goal active: stamp a receipt' in status.stdout and len(calls) == 2, (
                status.returncode, status.stdout, status.stderr)
            assert ' · 0 tokens' in status.stdout
            resumed = run('--continue', 'check stamp')
            assert resumed.returncode == 0 and len(calls) == 4
            assert sum(m.get('content') == receipt for m in calls[2]['messages']) == 1
            print('previous checkpoint readable: goal and completed receipt restored')
        finally:
            server.shutdown()
            listener.join()


if __name__ == '__main__':
    if os.geteuid() == 0:
        print('SKIP: root bypasses the read-only session fixture')
    else:
        with tempfile.TemporaryDirectory() as tmp:
            replay(Path(sys.argv[1]).resolve(), Path(tmp))
