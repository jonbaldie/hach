"""Interrupt headless Hach during its judge request, then resume the same goal."""

import argparse
import json
import os
from pathlib import Path
import signal
import subprocess
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


def replay(binary):
    judging = threading.Event()
    release = threading.Event()
    requests = []
    answer = "Signed receipt 741-K"

    class Endpoint(BaseHTTPRequestHandler):
        def do_POST(self):
            request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            requests.append(request)
            response = [answer, '{"ok":false}', "Done", '{"ok":true,"reason":"receipt checked"}'][len(requests)-1]
            if len(requests) == 2:
                judging.set()
                release.wait(15)
            body = json.dumps({"choices": [{"message": {"role": "assistant", "content": response}, "finish_reason": "stop"}], "usage": {"prompt_tokens": 4, "completion_tokens": 2, "total_tokens": 6, "cost": 0.125}}).encode()
            self.send_response(200)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            try:
                self.wfile.write(body)
            except (BrokenPipeError, ConnectionResetError):
                pass

        def log_message(self, *_):
            pass

    with tempfile.TemporaryDirectory() as workspace, ThreadingHTTPServer(("127.0.0.1", 0), Endpoint) as server:
        listener = threading.Thread(target=server.serve_forever, daemon=True)
        listener.start()
        try:
            env = dict(PATH=os.environ['PATH'], HOME=workspace, GHCRTS='-N2', LC_ALL='C.UTF-8')
            cmd = [binary, '--print', '--provider', 'openai-compatible', '--base-url', f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture']
            opts = dict(cwd=workspace, env=env, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            with subprocess.Popen(cmd + ['/goal produce a receipt'], **opts) as proc:
                try:
                    if not judging.wait(8):
                        raise RuntimeError('no judge request')
                    assert not requests[1].get('tools') and answer in json.dumps(requests[1]['messages'])
                    proc.send_signal(signal.SIGINT)
                    proc.communicate(timeout=5)
                    assert proc.returncode != 0
                finally:
                    release.set()
                    if proc.poll() is None:
                        proc.kill()
            status = subprocess.run(cmd + ['--continue', '/goal'], **opts, timeout=10, check=True)
            assert 'Goal active: produce a receipt' in status.stdout and len(requests) == 2
            resumed = subprocess.run(cmd + ['--continue', 'confirm the receipt'], **opts, timeout=10, check=True)
            assert 'Goal achieved' in resumed.stderr and len(requests) == 4
            kept = any(m.get('role') == 'assistant' and m.get('content') == answer for m in requests[2]['messages'])
            print(f'judge saw receipt: yes; restored goal: yes; resumed agent has receipt: {kept}')
            assert kept, 'resuming after interrupt discarded the completed agent answer'
        finally:
            release.set()
            server.shutdown()
            listener.join()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('hach', type=Path)
    replay(parser.parse_args().hach.resolve())
