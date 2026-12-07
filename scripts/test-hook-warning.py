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

Endpoint = import_module('test-autocompact').Endpoint
WARNING = 'Warning: pre_tool_use hook failed.'
MARK_RAN = "printf 'ran\\n' > hook-ran; "
FAILED = (MARK_RAN + ": FIXTURE_HOOK_ARG; printf '%s\\n' FIXTURE_HOOK_STDOUT; "
          "printf '%s\\n' \"$FIXTURE_HOOK_ENV\" >&2; exit 1")
MISSING = './fixture-missing-hook'
PRIVATE = ('FIXTURE_HOOK_ARG', 'FIXTURE_HOOK_STDOUT', 'fixture-private-stderr', MISSING)


def verify(binary, root, label, flags, command, channel):
    workspace = root / label
    settings = workspace / '.hach'
    settings.mkdir(parents=True)
    (settings / 'settings.json').write_text(json.dumps({'hooks': {'pre_tool_use': [
        {'handler': {'type': 'command', 'command': command}},
    ]}}), encoding='utf-8')
    (workspace / 'sample.txt').write_text('fixture file contents\n', encoding='utf-8')
    env = dict(PATH=os.environ['PATH'], HOME=str(root), XDG_CONFIG_HOME=str(root / 'config'),
               CLAUDE_CONFIG_DIR=str(root / 'claude'), GHCRTS='-N2',
               FIXTURE_HOOK_ENV='fixture-private-stderr')
    with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        server.requests = []
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': [
            {'id': 'fixture-read', 'type': 'function', 'function': {
                'name': 'read_file', 'arguments': json.dumps({'path': 'sample.txt'}),
            }},
        ]}, None), ({'role': 'assistant', 'content': 'Fixture answer.'}, None)]
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            run = subprocess.run([binary, '--provider', 'openai-compatible',
                                  '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                                  '--model', 'fixture', '--extended', *flags, 'Read sample.txt'],
                                 cwd=workspace, env=env, capture_output=True, text=True,
                                 encoding='utf-8', timeout=20)
        finally:
            server.shutdown()
            thread.join()

    assert run.returncode == 0, (label, 'unexpected exit', run.returncode)
    if 'json' in flags:
        assert json.loads(run.stdout) == {'answer': 'Fixture answer.'}, label
    else:
        assert 'Fixture answer.' in run.stdout, label
    _, followup = server.requests
    tool, = [m for m in followup['messages'] if m['role'] == 'tool']
    assert 'fixture file contents' in tool['content'], label
    if command != MISSING:
        assert (workspace / 'hook-ran').read_text(encoding='utf-8') == 'ran\n', label
    observed = run.stdout + run.stderr + json.dumps(followup)
    assert not any(value in observed for value in PRIVATE), f'{label}: hook data leaked'
    assert WARNING not in json.dumps(followup), f'{label}: warning went to the provider'
    counts = (run.stdout.count(WARNING), run.stderr.count(WARNING))
    expected = {'stdout': (1, 0), 'stderr': (0, 1), None: (0, 0)}[channel]
    passed = counts == expected
    print(f'{"PASS" if passed else "FAIL"} {label}: exit 0; read succeeded; '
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
    with tempfile.TemporaryDirectory(prefix='hach-hook-') as directory:
        sys.exit(not all([verify(binary, Path(directory), *case) for case in cases]))
