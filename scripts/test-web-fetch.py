#!/usr/bin/env python3
"""Check WebFetch with a local HTTP document and scripted provider."""
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer

spec = importlib.util.spec_from_file_location('wire', Path(__file__).with_name('test-autocompact.py'))
wire = importlib.util.module_from_spec(spec)
spec.loader.exec_module(wire)


class Endpoint(wire.Endpoint):
    def do_POST(self):
        if self.server.requests:
            self.server.tool_returned.set()
        super().do_POST()

    def do_GET(self):
        prefix, suffix, status = self.server.document
        self.send_response(status)
        self.send_header('Content-Length', str(len(prefix) + len(suffix)))
        self.end_headers()
        self.wfile.write(prefix)
        self.wfile.flush()
        if suffix:
            self.server.returned_before_suffix = self.server.tool_returned.wait(3)
            if not self.server.returned_before_suffix:
                self.wfile.write(suffix)


def check(binary, server, home):
    env = dict(PATH=os.environ['PATH'], HOME=home, CLAUDE_CONFIG_DIR=home,
               GHCRTS='-N2', LC_ALL='C.UTF-8', NO_PROXY='*')
    base = f'http://127.0.0.1:{server.server_port}'
    command = [binary, '-p', '--extended', '--provider', 'openai-compatible', '--model', 'fixture',
               '--base-url', f'{base}/v1', '--permission-mode', 'bypassPermissions', 'Fetch a document']

    def fetch(prefix, suffix=b'', status=200):
        server.document = (prefix, suffix, status)
        server.tool_returned = threading.Event()
        server.returned_before_suffix = False
        server.requests = []
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': [
            {'id': 'document', 'type': 'function', 'function': {
                'name': 'WebFetch', 'arguments': json.dumps({'url': f'{base}/document'}),
            }},
        ]}, None), wire.answer('done')]
        result = subprocess.run(command, cwd=home, env=env, text=True, capture_output=True, timeout=15)
        assert (result.returncode, result.stdout.strip(), len(server.requests)) == (0, 'done', 2), (
            result.returncode, result.stderr, len(server.requests))
        return wire.matched_tools(server.requests[-1]['messages'])['document']

    assert fetch('Hello, café'.encode() + b'\xff\n') == 'Hello, café\ufffd\n'
    assert 'HTTP 404' in fetch(b'not found', status=404)
    lines = 'short\n' * 1_000
    assert fetch((lines + 'omitted\n').encode()) == lines + '\n\n[Output truncated: showing 1000 lines / 6000 characters]'
    print('PASS: short output, invalid UTF-8, HTTP status and line limit', flush=True)

    text = '🍀' * 30_000
    assert fetch(text.encode()) == text
    output = fetch((text + '🍀🍀').encode(), b'end-of-document')
    assert server.returned_before_suffix, 'WebFetch waited for the rest of the document before returning'
    assert output == text + '\n\n[Output truncated: showing 1 lines / 30000 characters]', output[-120:]
    print('PASS: WebFetch returned a valid UTF-8 prefix before the remaining document arrived', flush=True)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-web-fetch-') as home, \
            ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            check(str(Path(sys.argv[1]).resolve()), server, home)
        finally:
            server.shutdown()
            thread.join()
