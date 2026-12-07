#!/usr/bin/env python3
"""Check that pre_tool_use failures warn without affecting a headless run."""
from http.server import ThreadingHTTPServer
from importlib import import_module
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
from threading import Thread
from time import monotonic, sleep

Endpoint = import_module('test-autocompact').Endpoint
WARNING = 'Warning: pre_tool_use hook failed.'
MARK_RAN = "printf 'ran\\n' > hook-ran; "
FAILED = (MARK_RAN + ": FIXTURE_HOOK_ARG; printf '%s\\n' FIXTURE_HOOK_STDOUT; "
          "printf '%s\\n' \"$FIXTURE_HOOK_ENV\" >&2; exit 1")
MISSING = './fixture-missing-hook'
PRIVATE = ('FIXTURE_HOOK_ARG', 'FIXTURE_HOOK_STDOUT', 'fixture-private-stderr', MISSING)
WAIT_FOR_TOOL = ('attempts=0; until [ -f release-hook ]; do '
                 '[ "$attempts" -lt 200 ] || exit 3; '
                 'attempts=$((attempts + 1)); sleep 0.05; done; ')


class AsyncHookEndpoint(Endpoint):
    def do_POST(self):
        if self.server.requests:
            self.server.release_hook.touch()
            deadline = monotonic() + 2
            while monotonic() < deadline and WARNING not in self.server.stderr.read_text(encoding='utf-8'):
                sleep(0.02)
        super().do_POST()


def verify(binary, root, label, flags, command, channel, *, background=False,
           tool_content='fixture file contents'):
    workspace = root / label
    settings = workspace / '.hach'
    settings.mkdir(parents=True)
    (settings / 'settings.json').write_text(json.dumps({'hooks': {'pre_tool_use': [
        {'handler': {'type': 'command', 'command': (WAIT_FOR_TOOL if background else '') + command},
         'async': background},
    ]}}), encoding='utf-8')
    (workspace / 'sample.txt').write_text('fixture file contents\n', encoding='utf-8')
    env = dict(PATH=os.environ['PATH'], HOME=str(root), XDG_CONFIG_HOME=str(root / 'config'),
               CLAUDE_CONFIG_DIR=str(root / 'claude'), GHCRTS='-N2',
               FIXTURE_HOOK_ENV='fixture-private-stderr')
    endpoint = AsyncHookEndpoint if background else Endpoint
    with ThreadingHTTPServer(('127.0.0.1', 0), endpoint) as server:
        server.release_hook = workspace / 'release-hook'
        server.stderr = workspace / 'cli-stderr'
        server.requests = []
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': [
            {'id': 'fixture-read', 'type': 'function', 'function': {
                'name': 'read_file', 'arguments': json.dumps({'path': 'sample.txt'}),
            }},
        ]}, None), ({'role': 'assistant', 'content': 'Fixture answer.'}, None)]
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            with server.stderr.open('wb') as stderr:
                run = subprocess.run([binary, '--provider', 'openai-compatible',
                                      '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                                      '--model', 'fixture', '--extended', *flags, 'Read sample.txt'],
                                     cwd=workspace, env=env, stdout=subprocess.PIPE, stderr=stderr,
                                     encoding='utf-8', timeout=20)
        finally:
            server.shutdown()
            thread.join()
        diagnostics = server.stderr.read_text(encoding='utf-8')

    assert run.returncode == 0, (label, 'unexpected exit', run.returncode)
    if 'json' in flags:
        assert json.loads(run.stdout) == {'answer': 'Fixture answer.'}, label
    else:
        assert 'Fixture answer.' in run.stdout, label
    _, followup = server.requests
    tool, = [m for m in followup['messages'] if m['role'] == 'tool']
    assert tool_content in tool['content'], label
    if command != MISSING:
        assert (workspace / 'hook-ran').read_text(encoding='utf-8') == 'ran\n', label
    observed = run.stdout + diagnostics + json.dumps(followup)
    assert not any(value in observed for value in PRIVATE), f'{label}: hook data leaked'
    assert WARNING not in json.dumps(followup), f'{label}: warning went to the provider'
    counts = (run.stdout.count(WARNING), diagnostics.count(WARNING))
    expected = {'stdout': (1, 0), 'stderr': (0, 1), None: (0, 0)}[channel]
    passed = counts == expected
    print(f'{"PASS" if passed else "FAIL"} {label}: exit 0; tool result verified; '
          f'warnings stdout={counts[0]} stderr={counts[1]}; '
          f'expected stdout={expected[0]} stderr={expected[1]}')
    return passed


if __name__ == '__main__':
    binary = str(Path(sys.argv[1]).resolve())
    cases = [
        ('failed-print-json', ('--print', '--output-format', 'json'), FAILED, 'stderr'),
        ('missing-print-json', ('--print', '--output-format', 'json'), MISSING, 'stderr'),
        ('failed-print-text', ('--print',), FAILED, 'stderr'),
        ('failed-verbose', ('--no-tui',), FAILED, 'stdout'),
        ('successful-print-json', ('--print', '--output-format', 'json'), MARK_RAN + 'exit 0', None),
    ]
    async_cases = [
        ('async-failed-print-json', ('--print', '--output-format', 'json'), FAILED, 'stderr'),
        ('async-failed-verbose', ('--no-tui',), FAILED, 'stderr'),
        ('async-successful-print-json', ('--print', '--output-format', 'json'), MARK_RAN + 'exit 0', None),
    ]
    with tempfile.TemporaryDirectory(prefix='hach-hook-') as directory:
        root = Path(directory)
        results = [verify(binary, root, *case) for case in cases]
        results.append(verify(binary, root, 'denied-print-json', ('--print', '--output-format', 'json'),
                              MARK_RAN + 'exit 2', None, tool_content='Execution blocked by PreToolUse hook.'))
        results.extend(verify(binary, root, *case, background=True) for case in async_cases)
        sys.exit(not all(results))
