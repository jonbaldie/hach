#!/usr/bin/env python3
"""Exercise the public Go provider through an isolated HTTPS recording endpoint."""
import difflib
import http.server
import json
import os
import re
import ssl
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

GO = 'opencode.ai:443'
KEY = 'fixture-go-token'
MODEL = 'muse-ember-1.1-free'


class QuietHandler(http.server.BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass


class Proxy(QuietHandler):
    def do_CONNECT(self):
        self.server.targets.append(self.path)
        if self.path not in (GO, 'compatible.test:443'):
            self.send_error(502)
            return
        self.send_response(200)
        self.end_headers()
        try:
            with self.server.tls.wrap_socket(self.connection, server_side=True) as tls:
                tls.settimeout(10)
                Api(tls, self.client_address, self.server)
        except (ssl.SSLError, BrokenPipeError, ConnectionResetError):
            pass


class Api(QuietHandler):
    def reply(self, body, status=200, headers=()):
        data = json.dumps(body).encode()
        self.send_response(status)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(data)))
        for name, value in headers:
            self.send_header(name, value)
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        self.server.catalogs.append((self.headers['Host'], self.path, self.headers['Authorization']))
        if self.headers['Host'] == 'opencode.ai':
            body, status, headers = self.server.go_catalog
            return self.reply(body, status, headers)
        self.reply({'data': [{'id': 'fixture-model'}]})

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        assert 'reasoning' not in request, 'Chat Completions request used OpenRouter reasoning format'
        messages = [m for m in request['messages'] if m['role'] != 'system']
        prompt = next(m['content'] for m in reversed(messages) if m['role'] == 'user')
        self.server.calls.append({
            'host': self.headers['Host'], 'path': self.path,
            'authorization': self.headers['Authorization'],
            'user_agent': self.headers['User-Agent'], 'session': self.headers['x-opencode-session'],
            'model': request['model'], 'effort': request.get('reasoning_effort', 'omitted'),
            'roles': [m['role'] for m in messages],
        })
        if '<transcript>' in prompt:
            return self.reply({'choices': [{'message': {'role': 'assistant', 'content': 'Yes.'}}]})
        if prompt == 'retired explicit':
            return self.reply({'error': {'message': 'model not found'}}, 404)
        if prompt == 'reject':
            return self.reply({'error': {'message': f'bad credential {KEY}'}}, 401)
        if prompt == 'redirect':
            return self.reply({}, 307, [('Location', 'https://redirect.test/steal')])
        if prompt == 'retry' and sum(c['session'] == self.server.calls[-1]['session']
                                     and c['host'] == 'opencode.ai' for c in self.server.calls) == 1:
            self.connection.shutdown(2)
            return
        message = {'role': 'assistant', 'content': f'fixture answer for {prompt}'}
        if prompt == 'run tool' and messages[-1]['role'] == 'user':
            message = {'role': 'assistant', 'tool_calls': [{
                'id': 'fixture-call', 'type': 'function', 'function': {
                    'name': 'bash', 'arguments': json.dumps({'command': 'printf fixture-tool-result'}),
                },
            }]}
        elif prompt == 'run tool':
            assert 'fixture-tool-result' in messages[-1]['content'], messages[-1]
        self.reply({'choices': [{'message': message, 'finish_reason': 'stop'}]})


def make_tls(root):
    cert, key = root / 'fixture.pem', root / 'fixture.key'
    conf = root / 'openssl.cnf'
    conf.write_text('[req]\nprompt = no\ndistinguished_name = dn\nx509_extensions = v3\n'
                    '[dn]\nCN = opencode.ai\n[v3]\nsubjectAltName = DNS:opencode.ai,DNS:compatible.test\n'
                    'basicConstraints = critical,CA:TRUE\n', encoding='utf-8')
    subprocess.run(['openssl', 'req', '-x509', '-newkey', 'rsa:2048', '-nodes', '-days', '2',
                    '-config', str(conf), '-out', str(cert), '-keyout', str(key)],
                   check=True, capture_output=True, timeout=15)
    assert ssl.HAS_TLSv1_3, 'This fixture needs a Python built with TLS 1.3 support'
    tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    tls.minimum_version = ssl.TLSVersion.TLSv1_3
    tls.load_cert_chain(cert, key)
    return cert, tls


def normalize_calls(calls, version):
    ids = {}
    normalized = []
    for call in calls:
        sid = call['session']
        if sid is not None:
            assert re.fullmatch(r'sess-[0-9a-f]+', sid), sid
            ids.setdefault(sid, f'session-{len(ids) + 1}')
        agent = call['user_agent']
        normalized.append(dict(call, session=ids.get(sid),
                               user_agent='hach/<version>' if agent == f'hach/{version}' else agent))
    return normalized


def assert_golden(value):
    path = Path(__file__).parent / 'fixtures' / 'opencode-go.json'
    expected = path.read_text(encoding='utf-8')
    actual = json.dumps(value, indent=2, sort_keys=True) + '\n'
    assert actual == expected, '\n' + ''.join(difflib.unified_diff(
        expected.splitlines(keepends=True), actual.splitlines(keepends=True), str(path), 'observed'))


def cli_contract(binary, workspace, env, server):
    def run(*args, **override):
        return subprocess.run([binary, '-p', '--output-format', 'json', *args], cwd=workspace,
                              env={**env, **override}, stdin=subprocess.DEVNULL,
                              capture_output=True, text=True, timeout=20)

    def success(prompt, *args, **override):
        result = run(*args, prompt, **override)
        assert (result.returncode, json.loads(result.stdout).get('answer')) == (
            0, f'fixture answer for {prompt}'), (result.stdout, result.stderr)

    def failure(prompt, *args, **override):
        result = run(*args, prompt, **override)
        assert result.returncode == 1, (result.stdout, result.stderr)
        for secret in (KEY, 'wrong-provider-key', 'pi-only-key', 'X-Fixture: injection'):
            assert secret not in result.stdout + result.stderr, 'Credential leaked in failure output'
        return json.loads(result.stdout)['error']

    go = ('--provider', 'opencode-go')
    before = len(server.targets)
    errors = {
        'missing_key': failure('unreachable', *go, OPENCODE_API_KEY=' ', OPENAI_API_KEY='wrong-provider-key',
                               OPENROUTER_API_KEY='wrong-provider-key'),
        'invalid_key': failure('unreachable', *go, OPENCODE_API_KEY='first\r\nX-Fixture: injection'),
        'custom_url': failure('unreachable', *go, '--base-url', 'https://redirect.test/v1'),
    }
    assert len(server.targets) == before, server.targets
    success('run tool', *go, '--permission-mode', 'bypassPermissions')
    success('resume', *go, '--continue')
    dotenv = workspace / '.env'
    dotenv.write_text('OPENCODE_API_KEY=fixture-dotenv-key\n', encoding='utf-8')
    success('dotenv key', *go, OPENCODE_API_KEY='')
    success('process key wins', *go)
    dotenv.unlink()
    success('env provider', '--model', 'fixture-model', '--effort', 'max', HACH_PROVIDER='opencode-go')
    settings = workspace / '.hach' / 'settings.json'
    settings.parent.mkdir(exist_ok=True)
    settings.write_text(json.dumps({'llm_provider': 'opencode-go', 'model': 'fixture-model',
                                    'llm_base_url': 'https://redirect.test/v1'}), encoding='utf-8')
    success('settings provider', OPENAI_BASE_URL='https://redirect.test/v1')
    errors['remote_401'] = failure('reject', *go)
    errors['redirect'] = failure('redirect', *go)
    success('compatible', '--provider', 'openai-compatible', '--base-url', 'https://compatible.test/v1',
            '--model', 'other-model', OPENAI_API_KEY='other-key')
    compatible = ('--provider', 'openai-compatible', '--base-url', 'https://compatible.test/v1',
                  '--model', 'other-model', '--permission-mode', 'plan')
    judge_env = {'OPENAI_API_KEY': 'other-key', 'HACH_GOAL_EVALUATOR_PROVIDER': 'opencode-go',
                 'HACH_GOAL_NO_PROGRESS_LIMIT': '1', 'HACH_GOAL_TRUST': json.dumps({str(workspace): True})}
    result = run(*compatible, '/goal finish', **judge_env, HACH_GOAL_EVALUATOR_MODEL='judge-model')
    assert result.returncode == 0, (result.stdout, result.stderr)
    errors['missing_judge_key'] = failure('/goal finish', *compatible, **judge_env, OPENCODE_API_KEY=' ')
    assert set(server.targets) == {GO, 'compatible.test:443'}, server.targets
    settings.unlink()
    return errors


def tui_contract(binary, workspace, env, root):
    socket = root / 'go.sock'

    def tmux(*args):
        return subprocess.run(['tmux', '-S', socket, '-f', '/dev/null', '-u', *args], env=env, cwd=workspace,
                              check=True, capture_output=True, text=True, timeout=8).stdout

    def submit(text):
        tmux('send-keys', '-l', '--', text)
        tmux('send-keys', 'Enter')

    def wait(*strings):
        deadline = time.monotonic() + 20
        while time.monotonic() < deadline:
            pane = tmux('capture-pane', '-p')
            if all(s in pane for s in strings):
                return
            time.sleep(0.1)
        raise AssertionError((strings, pane))

    try:
        tmux('new-session', '-d', '-x', '120', '-y', '32', binary, '--provider', 'opencode-go')
        wait('● idle')
        submit('retry')
        wait('fixture answer for retry', '✔ ready')
        submit('/clear')
        wait('No dialogue yet')
        submit('after clear')
        wait('fixture answer for after clear', '✔ ready')
        submit('/model openai-compatible fixture-model')
        wait('Model switched to: fixture-model')
        submit('compatible switch')
        wait('fixture answer for compatible switch', '✔ ready')
        submit(f'/model opencode-go {MODEL}')
        wait(f'Model switched to: {MODEL}')
        submit('go switch back')
        wait('fixture answer for go switch back', '✔ ready')
    finally:
        if socket.exists():
            tmux('kill-server')


def go_model(model, *, kind='chat', tools=True, training=False, input_price=0, output_price=0, cache_price=0):
    return {'id': model, 'type': kind, 'capabilities': {'tools': {'supported': tools}},
            'go': {'training': training}, 'cost': {'text': {
                'input': {'price': input_price, 'cache': {'read': cache_price}},
                'output': {'price': output_price},
            }}}


def default_contract(binary, workspace, env, server):
    paid_request = go_model('aa-paid-request')
    paid_request['cost']['request'] = {'price': 1}
    rejected = [paid_request, go_model('aa-paid-input', input_price=1), go_model('aa-paid-output', output_price=1),
                go_model('aa-paid-cache', cache_price=1), go_model('aa-cache-price-unknown', cache_price=None),
                go_model('aa-no-tools', tools=False), go_model('aa-training', training=True),
                go_model('aa-no-privacy', training=None), go_model('aa-embedding', kind='embedding'),
                go_model('aa-string-price', input_price='0'), go_model('aa blank'), go_model(KEY),
                go_model('aa-contradiction'), go_model('aa-contradiction', output_price=1),
                {'id': 'aa-unknown'}]
    choices = [go_model('z-free'), *rejected, go_model('b-free')]
    go = ('--provider', 'opencode-go')

    def run(label, payload, model, *, status=200, headers=(), flags=(), gets=1, prompt='default', extra=None):
        server.calls.clear()
        server.catalogs.clear()
        server.targets.clear()
        server.go_catalog = (payload, status, headers)
        result = subprocess.run([binary, '-p', '--output-format', 'json', *flags, prompt], cwd=workspace,
                                env={**env, **(extra or {})}, stdin=subprocess.DEVNULL,
                                capture_output=True, text=True, timeout=20)
        assert server.catalogs == [('opencode.ai', '/inference/go/v1/models', f'Bearer {KEY}')] * gets
        assert set(server.targets) <= {GO, 'compatible.test:443'}, server.targets
        assert KEY not in result.stdout + result.stderr
        result_json = json.loads(result.stdout)
        go_calls = [call['model'] for call in server.calls if call['host'] == 'opencode.ai']
        assert go_calls == ([] if model is None else [model]), go_calls
        compatible_calls = [call['model'] for call in server.calls if call['host'] == 'compatible.test']
        assert compatible_calls == (['other-model'] if prompt == '/goal finish' else []), compatible_calls
        if model is None:
            assert result.returncode == 1, (result.stdout, result.stderr)
        elif prompt == 'retired explicit':
            assert result.returncode == 1 and 'model not found' in result_json['error']
        else:
            assert result.returncode == 0 and result_json.get('answer'), (result.stdout, result.stderr)
        return {'case': label, 'models_requested': go_calls, 'diagnostic': result_json.get('error'),
                'announced': next((line for line in result.stderr.splitlines()
                                   if 'selected another free model' in line), None)}

    cases = [run('preferred', {'data': choices + [go_model(MODEL)]}, MODEL, flags=go),
             run('retired', {'data': choices}, 'b-free', flags=go),
             run('preferred now paid', {'data': [go_model(MODEL, output_price=1), *choices]}, 'b-free', flags=go),
             run('no safe models', {'data': rejected}, None, flags=go),
             run('empty catalog', {'data': []}, None, flags=go),
             run('malformed catalog', {'data': {}}, None, flags=go),
             run('catalog unavailable', {}, None, status=503, flags=go),
             run('catalog rejected key', {'error': KEY}, None, status=401, flags=go),
             run('catalog redirect refused', {}, None, status=307, flags=go,
                 headers=[('Location', 'https://redirect.test/models')]),
             run('explicit CLI pin survives a catalog outage', {}, 'manual-model', status=503,
                 flags=(*go, '--model', 'manual-model'), gets=0),
             run('explicit retired CLI pin is not replaced', {'data': choices}, MODEL,
                 flags=(*go, '--model', MODEL), gets=0, prompt='retired explicit')]
    settings = workspace / '.hach' / 'settings.json'
    settings.parent.mkdir(exist_ok=True)
    settings.write_text(json.dumps({'llm_provider': 'opencode-go', 'model': 'settings-model'}), encoding='utf-8')
    cases.append(run('settings pin bypasses discovery', {}, 'settings-model', status=503, gets=0))
    settings.unlink()
    compatible = ('--provider', 'openai-compatible', '--base-url', 'https://compatible.test/v1',
                  '--model', 'other-model', '--permission-mode', 'plan')
    judge_env = {'OPENAI_API_KEY': 'other-key', 'HACH_GOAL_EVALUATOR_PROVIDER': 'opencode-go',
                 'HACH_GOAL_TRUST': json.dumps({str(workspace): True}), 'HACH_GOAL_NO_PROGRESS_LIMIT': '1'}
    cases.append(run('implicit Go judge', {'data': choices}, 'b-free', flags=compatible,
                     prompt='/goal finish', extra=judge_env))
    cases.append(run('implicit Go judge has no safe model', {'data': rejected}, None, flags=compatible,
                     prompt='/goal finish', extra=judge_env))
    server.go_catalog = ({'data': [go_model(MODEL), {'id': 'fixture-model'}]}, 200, ())
    server.calls.clear()
    server.catalogs.clear()
    server.targets.clear()
    return cases


def verify(binary, root):
    cert, tls = make_tls(root)
    home, workspace = root / 'home', root / 'workspace'
    workspace.mkdir()
    pi_auth = home / '.pi' / 'agent' / 'auth.json'
    pi_auth.parent.mkdir(parents=True)
    pi_auth.write_text(json.dumps({'opencode-go': {'type': 'api_key', 'key': 'pi-only-key'}}), encoding='utf-8')
    with http.server.ThreadingHTTPServer(('127.0.0.1', 0), Proxy) as server:
        server.tls, server.targets, server.calls, server.catalogs = tls, [], [], []
        proxy = f'http://127.0.0.1:{server.server_port}'
        env = {'HOME': str(home), 'PATH': os.environ['PATH'], 'XDG_CONFIG_HOME': str(home / '.config'),
               'XDG_DATA_HOME': str(home / '.local' / 'share'), 'XDG_STATE_HOME': str(home / '.local' / 'state'),
               'TERM': 'xterm-256color', 'LANG': 'en_US.UTF-8', 'https_proxy': proxy, 'http_proxy': proxy,
               'SSL_CERT_FILE': str(cert), 'OPENCODE_API_KEY': KEY,
               'HACH_GOAL_TRUST': json.dumps({str(workspace.resolve()): True})}
        version = subprocess.check_output([binary, '--version'], env=env, text=True, timeout=8).strip().split()[-1]
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            defaults = default_contract(binary, workspace, env, server)
            errors = cli_contract(binary, workspace, env, server)
            tui_contract(binary, workspace, dict(env, OPENAI_BASE_URL='https://compatible.test/v1',
                                                 OPENAI_API_KEY='other-key'), root)
            assert_golden({'defaults': defaults, 'errors': errors, 'requests': normalize_calls(server.calls, version),
                           'catalogs': sorted(set(server.catalogs))})
        finally:
            server.shutdown()
            thread.join(timeout=5)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-go-') as tmp:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
    print('PASS OpenCode Go CLI, wire golden, and negative cases')
