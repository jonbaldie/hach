#!/usr/bin/env python3
"""Exercise model discovery, switching, effort, and favorites with two local providers."""
import json
from contextlib import ExitStack
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
from threading import Thread
import time

class Endpoint(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def respond(self, payload, status=200):
        body = json.dumps(payload).encode()
        self.send_response(status)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        self.server.calls.append(('GET', self.path, self.headers.get('Authorization'), None))
        if self.server.catalog_status == 200:
            self.respond({'data': [None, {'id': 'broken\nid'},
                                   {'id': self.server.catalog_model, 'supported_reasoning_efforts': ['high'],
                                    'name': False, 'context_length': 'unknown'}]})
        else:
            self.respond({}, self.server.catalog_status)

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        self.server.calls.append(('POST', self.path, self.headers.get('Authorization'), body))
        if self.server.turn_status != 200:
            self.respond({'error': {'message': 'Fixture rejected this turn'}}, self.server.turn_status)
        else:
            self.respond({'choices': [{'finish_reason': 'stop', 'message': {'content': self.server.receipt}}]})


def verify(binary, root, stack):
    def listen(receipt, catalog_model):
        server = stack.enter_context(ThreadingHTTPServer(('127.0.0.1', 0), Endpoint))
        server.calls, server.receipt, server.catalog_model = [], receipt, catalog_model
        server.catalog_status = server.turn_status = 200
        Thread(target=server.serve_forever, daemon=True).start()
        stack.callback(server.shutdown)
        return server, f'http://127.0.0.1:{server.server_port}/v1'

    first, first_url = listen('ORIGINAL RECEIPT 8192', 'first-fixture-model')
    second, second_url = listen('SWITCHED RECEIPT 9917', 'second-catalog-model')
    home, workspace = root / 'home', root / 'workspace'
    home.mkdir()
    workspace.mkdir()
    env = {k: os.environ[k] for k in ('PATH', 'LANG', 'LC_ALL', 'TMPDIR') if k in os.environ}
    env.update(HOME=str(home), XDG_CONFIG_HOME=str(home / '.config'), TERM='xterm-256color',
               GHCRTS='-N2', OPENROUTER_API_KEY='token-OR', OPENAI_API_KEY='token-OAI',
               OPENAI_BASE_URL=second_url, HACH_GOAL_TRUST=json.dumps({str(workspace.resolve()): True}))

    socket = root / 'catalog.sock'

    def tmux(*args, check=True):
        result = subprocess.run(['tmux', '-S', os.path.relpath(socket, workspace), '-f', '/dev/null', '-u', *args],
                                cwd=workspace, env=env, capture_output=True, text=True, timeout=8)
        if check and result.returncode:
            raise RuntimeError(f'tmux {args[0]} failed on {socket.name}: {result.stderr.strip()}')
        return result.stdout

    def wait(*texts):
        deadline = time.monotonic() + 15
        while True:
            pane = tmux('capture-pane', '-p')
            if all(text in pane for text in texts):
                return pane
            assert time.monotonic() < deadline, f'missing one or more of {texts!r}:\n{pane}'
            time.sleep(0.04)

    def submit(text):
        tmux('send-keys', '-l', text)
        tmux('send-keys', 'Enter')

    argv = [binary, '--provider', 'openrouter', '--base-url', first_url]
    try:
        tmux('new-session', '-d', '-x', '120', '-y', '32', shlex.join(argv))
        wait('Prompt (Active)')
        submit('Preserve this first user turn')
        wait(first.receipt, '✔ ready')
        first_turn = next(body for method, _, _, body in first.calls if method == 'POST')
        assert first_turn['model'] == 'first-fixture-model' and 'reasoning' not in first_turn, first_turn
        submit('/model')
        wait('second-catalog-model')
        tmux('send-keys', '-l', 'second-catalog-model')
        tmux('send-keys', 'Tab')
        picker = wait('* openai-compatible:second-catalog-model')
        if dest := os.environ.get('HACH_PICKER_CAPTURE'):
            Path(dest).write_text(picker, encoding='utf-8')
        tmux('send-keys', 'Enter')
        wait('Model switched to: second-catalog-model')
        submit('/effort low')
        wait('Supported effort levels: default, high')
        submit('/effort')
        wait('Provider default')
        tmux('send-keys', 'Down', 'Enter')
        wait('Reasoning effort: high')
        submit('Read the earlier receipt')
        pane = wait(second.receipt, '✔ ready')
        assert 'token-OAI' not in pane and 'token-OR' not in pane
        first_request, = [call for call in first.calls if call[0] == 'POST']
        second_request, = [call for call in second.calls if call[0] == 'POST']
        assert first_request[1:3] == ('/v1/chat/completions', 'Bearer token-OR')
        assert second_request[1:3] == ('/v1/chat/completions', 'Bearer token-OAI')
        body = second_request[3]
        assert body['model'] == 'second-catalog-model', body
        assert body['reasoning_effort'] == 'high', body
        assert [(m['role'], m['content']) for m in body['messages'] if m['role'] != 'system'] == [
            ('user', 'Preserve this first user turn'), ('assistant', first.receipt),
            ('user', 'Read the earlier receipt')]
        assert ('GET', '/v1/models', 'Bearer token-OAI', None) in second.calls
        assert all(call[2] == 'Bearer token-OR' for call in first.calls)
        assert all(call[2] == 'Bearer token-OAI' for call in second.calls)
        meta, = (home / '.hach' / 'sessions').glob('*/*.meta.json')
        assert json.loads(meta.read_text())['provider'] == 'openai-compatible'
        if dest := os.environ.get('HACH_TUI_CAPTURE'):
            Path(dest).write_text(pane, encoding='utf-8')
        submit('/model same-provider-manual')
        wait('Model switched to: same-provider-manual')
        second.receipt = 'EFFORT RESET RECEIPT 5510'
        submit('Use defaults on the new model')
        wait(second.receipt, '✔ ready')
        reset = [call[3] for call in second.calls if call[0] == 'POST'][-1]
        assert reset['model'] == 'same-provider-manual' and 'reasoning_effort' not in reset, reset
        submit('/model openrouter manual-fixture-id')
        wait('Model switched to: manual-fixture-id')
        second.catalog_status = 401
        tmux('send-keys', 'C-p')
        wait('Model switch failed: The provider rejected the model catalog credentials.')
        submit('/config')
        wait('provider=openrouter, model=manual-fixture-id')
        second.catalog_status = 200
        tmux('send-keys', 'C-p')
        submit('/config')
        wait('provider=openai-compatible, model=second-catalog-model')
        assert json.loads((home / '.hach' / 'model-favorites.json').read_text()) == [
            {'provider': 'openai-compatible', 'model': 'second-catalog-model'}]
        submit('/model openrouter first-fixture-model')
        wait('Model switched to: first-fixture-model')
        second.catalog_status = 404
        second.receipt = 'MANUAL RECEIPT 4431'
        submit('/model openai-compatible unlisted-manual-id')
        wait('Model switched to: unlisted-manual-id')
        submit('Use the manual model without a catalog')
        wait(second.receipt, '✔ ready')
        manual = [call for call in second.calls if call[0] == 'POST'][-1]
        assert manual[2] == 'Bearer token-OAI'
        assert manual[3]['model'] == 'unlisted-manual-id'
        assert 'reasoning_effort' not in manual[3]
    finally:
        tmux('kill-server', check=False)

    socket = root / 'unused-acp.sock'
    agy = root / 'agy'
    agy.write_text('''#!/usr/bin/env python3
import json
import sys

for line in sys.stdin:
    request = json.loads(line)
    method = request['method']
    if method == 'initialize':
        result = {'protocolVersion': 1}
    elif method == 'session/new':
        result = {'sessionId': 'fixture-acp-id', 'models': {
            'availableModels': [{'modelId': 'acp-fixture-model'}],
            'currentModelId': 'acp-fixture-model'}}
    elif method == 'session/close':
        result = {}
    else:
        raise SystemExit('Unexpected fixture method: ' + method)
    print(json.dumps({'jsonrpc': '2.0', 'id': request['id'], 'result': result}), flush=True)
''')
    agy.chmod(0o700)
    env['HACH_AGY_BIN'] = str(agy)
    second.turn_status = 401
    sessions = home / '.hach' / 'sessions'
    before_meta = set(sessions.glob('*/*.meta.json'))
    before_acp = set(sessions.glob('*/*.acp.json'))
    acp_argv = [binary, '--provider', 'antigravity']
    stderr = root / 'unused-acp.stderr'
    try:
        tmux('new-session', '-d', '-x', '120', '-y', '32',
             shlex.join(acp_argv) + ' 2>' + shlex.quote(str(stderr)))
        wait('Prompt (Active)')
        submit('/model openai-compatible second-catalog-model')
        wait('Model switched to: second-catalog-model')
        submit('Say hello')
        wait('HTTP 401')
        submit('/quit')
        deadline = time.monotonic() + 8
        while tmux('list-sessions', check=False):
            assert time.monotonic() < deadline, 'TUI did not exit on /quit'
            time.sleep(0.04)
        sidecar_attempt = 'ACP session sidecar update error.' in stderr.read_text()
        print(f'ACP sidecar attempted after failed save: {sidecar_attempt}', flush=True)
        assert not sidecar_attempt, 'sidecar update ran after session save failed'
        assert any(sessions.glob('*/')), 'private session storage is unavailable'
        assert set(sessions.glob('*/*.meta.json')) == before_meta, 'unexpected saved session'
        added = set(sessions.glob('*/*.acp.json')) - before_acp
        print(f'Unanswered switched turn left {len(added)} ACP sidecars', flush=True)
        assert not added, 'ACP sidecar without a saved session'
    finally:
        tmux('kill-server', check=False)
        second.turn_status = 200
        env.pop('HACH_AGY_BIN')

    socket = root / 'workspace.sock'
    env.pop('OPENAI_BASE_URL')
    env.pop('OPENAI_API_KEY')
    (workspace / '.env').write_text(f'OPENAI_BASE_URL={second_url}\nOPENAI_API_KEY=workspace-only\n')
    before = len(second.calls)
    try:
        tmux('new-session', '-d', '-x', '120', '-y', '32', shlex.join(argv))
        wait('Prompt (Active)')
        submit('/model openai-compatible workspace-only')
        wait('Configure openai-compatible before selecting its models.')
        assert len(second.calls) == before
    finally:
        tmux('kill-server', check=False)

if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-route-') as tmp, ExitStack() as stack:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve(), stack)
    print('PASS: next turn changed provider and effort; picker, favorites, manual selection, history, session, and credentials verified')
