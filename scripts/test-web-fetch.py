#!/usr/bin/env python3
"""Check WebFetch SSRF and permission boundaries through the public CLI."""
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
        self.server.document_requests += 1
        body = b'private document'
        self.send_response(200)
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)


def check(binary, server, home):
    env = dict(PATH=os.environ['PATH'], HOME=home, CLAUDE_CONFIG_DIR=home,
               GHCRTS='-N2', LC_ALL='C.UTF-8', NO_PROXY='*')
    base = f'http://127.0.0.1:{server.server_port}'
    command = [binary, '-p', '--extended', '--provider', 'openai-compatible', '--model', 'fixture',
               '--base-url', f'{base}/v1', '--permission-mode', 'bypassPermissions', 'Fetch a document']

    def fetch(url, mode='bypassPermissions'):
        server.tool_returned = threading.Event()
        server.requests = []
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': [
            {'id': 'document', 'type': 'function', 'function': {
                'name': 'WebFetch', 'arguments': json.dumps({'url': url}),
            }},
        ]}, None), wire.answer('done')]
        args = list(command)
        args[args.index('bypassPermissions')] = mode
        result = subprocess.run(args, cwd=home, env=env, text=True, capture_output=True, timeout=15)
        if mode == 'default':
            assert result.returncode != 0 and len(server.requests) == 2, (
                result.returncode, result.stderr, len(server.requests))
            return result.stdout + result.stderr
        assert (result.returncode, result.stdout.strip(), len(server.requests)) == (0, 'done', 2), (
            result.returncode, result.stderr, len(server.requests))
        return wire.matched_tools(server.requests[-1]['messages'])['document']

    blocked = [
        f'{base}/document',
        f'http://localhost:{server.server_port}/document',
        'http://169.254.169.254/latest/meta-data/',
        'http://[::1]:1/private',
    ]
    for url in blocked:
        output = fetch(url)
        assert 'non-public network address' in output, (url, output)
    assert server.document_requests == 0, server.document_requests
    print('PASS: loopback, localhost DNS, metadata IPv4, and IPv6 are blocked before connection', flush=True)

    denied = fetch(f'{base}/document', mode='default')
    assert 'permission denied' in denied.lower() and 'webfetch' in denied.lower(), denied
    assert server.document_requests == 0, server.document_requests
    print('PASS: WebFetch requires explicit permission in the default mode', flush=True)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-web-fetch-', dir=Path.cwd()) as home, \
            ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        server.document_requests = 0
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            check(str(Path(sys.argv[1]).resolve()), server, home)
        finally:
            server.shutdown()
            thread.join()
