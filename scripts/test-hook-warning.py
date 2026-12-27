#!/usr/bin/env python3
"""Check PreToolUse warnings through the public CLI and TUI."""
import fcntl
from http.server import ThreadingHTTPServer
from importlib import import_module
import json
import os
from pathlib import Path
import pty
import select
import struct
import subprocess
import sys
import tempfile
import termios
from threading import Thread
from time import monotonic, sleep

Endpoint = import_module('test-autocompact').Endpoint
WARNING = 'Warning: pre_tool_use hook failed.'
MARK_RAN = "printf 'ran\\n' > hook-ran; "
FAILED = (": FIXTURE_HOOK_ARG; printf '%s\\n' FIXTURE_HOOK_STDOUT; "
          "printf '%s\\n' \"$FIXTURE_HOOK_ENV\" >&2; " + MARK_RAN + 'exit 1')
MISSING = './fixture-missing-hook'
PRIVATE = ('FIXTURE_HOOK_ARG', 'FIXTURE_HOOK_STDOUT', 'fixture-private-stderr', MISSING)
WAIT_FOR_RELEASE = ('attempts=0; until [ -f release-hook ]; do '
                    '[ "$attempts" -lt 600 ] || exit 3; '
                    'attempts=$((attempts + 1)); sleep 0.05; done; ')
READ = ({'role': 'assistant', 'content': None, 'tool_calls': [
    {'id': 'fixture-read', 'type': 'function', 'function': {
        'name': 'read_file', 'arguments': json.dumps({'path': 'sample.txt'}),
    }},
]}, None)
ANSWER = ({'role': 'assistant', 'content': 'Fixture answer.'}, None)


class AsyncHookEndpoint(Endpoint):
    def do_POST(self):
        if self.server.requests:
            self.server.release_hook.touch()
            deadline = monotonic() + 2
            while monotonic() < deadline and WARNING not in self.server.stderr.read_text(encoding='utf-8'):
                sleep(0.02)
        super().do_POST()


def fixture(root, label, command, background):
    workspace = root / label
    settings = workspace / '.hach'
    settings.mkdir(parents=True)
    (settings / 'settings.json').write_text(json.dumps({'hooks': {'pre_tool_use': [
        {'handler': {'type': 'command', 'command': (WAIT_FOR_RELEASE if background else '') + command},
         'async': background},
    ]}}), encoding='utf-8')
    (workspace / 'sample.txt').write_text('fixture file contents\n', encoding='utf-8')
    env = dict(PATH=os.environ['PATH'], HOME=str(root), XDG_CONFIG_HOME=str(root / 'config'),
               CLAUDE_CONFIG_DIR=str(root / 'claude'), GHCRTS='-N2', TERM='xterm-256color',
               LC_ALL='C.UTF-8', FIXTURE_HOOK_ENV='fixture-private-stderr',
               HACH_GOAL_TRUST=json.dumps({str(workspace.resolve()): True}))
    return workspace, env


def hach_command(binary, server, *flags):
    return [binary, '--provider', 'openai-compatible', '--model', 'fixture', '--extended',
            '--base-url', f'http://127.0.0.1:{server.server_port}/v1', *flags, 'Read sample.txt']


def verify(binary, root, label, flags, command, channel, *, background=False,
           tool_content='fixture file contents'):
    workspace, env = fixture(root, label, command, background)
    endpoint = AsyncHookEndpoint if background else Endpoint
    with ThreadingHTTPServer(('127.0.0.1', 0), endpoint) as server:
        server.release_hook = workspace / 'release-hook'
        server.stderr = workspace / 'cli-stderr'
        server.requests = []
        server.replies = [READ, ANSWER]
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            with server.stderr.open('wb') as stderr:
                run = subprocess.run(hach_command(binary, server, *flags),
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


def verify_tui(binary, root, label):
    workspace, env = fixture(root, label, FAILED, background=True)
    released = workspace / 'release-hook'
    ran = workspace / 'hook-ran'
    warning = WARNING.encode()
    next_answer = 'Fixture follow-up answer.'
    expect_warning = label == 'tui-after-idle'
    with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        server.requests = []
        server.replies = [READ, ANSWER, ({'role': 'assistant', 'content': next_answer}, None)]
        master, slave = pty.openpty()
        thread = Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 130, 0, 0))
            cmd = hach_command(binary, server, '--permission-mode', 'dontAsk')
            with subprocess.Popen(cmd, cwd=workspace, env=env, stdin=slave, stdout=slave,
                                  stderr=slave, start_new_session=True) as proc:
                output = bytearray()

                def pump():
                    assert proc.poll() is None, f'{label}: TUI exited'
                    if select.select([master], [], [], 0.05)[0]:
                        output.extend(os.read(master, 65536))

                def wait(predicate, missing):
                    deadline = monotonic() + 6
                    while not predicate():
                        assert monotonic() < deadline, f'{label}: {missing}'
                        pump()

                def see(*texts):
                    wait(lambda: all(text in output for text in texts), f'missing {texts!r}')

                def send(text):
                    os.write(master, text + b'\r')

                try:
                    see(ANSWER[0]['content'].encode(), '✔ ready'.encode())
                    assert not ran.exists() and warning not in output, f'{label}: released too early'
                    _, followup = server.requests
                    tool, = [m for m in followup['messages'] if m['role'] == 'tool']
                    assert 'fixture file contents' in tool['content'], f'{label}: read did not finish'
                    if label == 'tui-after-switch':
                        send(b'/model other-fixture')
                        see(b'Model switched to: other-fixture')
                        send(b'/model fixture')
                        see(b'Model switched to: fixture (')
                    elif label == 'tui-after-clear':
                        send(b'/clear')
                    if not expect_warning:
                        send(b'Follow up')
                        see(next_answer.encode())
                    released.touch()
                    wait(ran.is_file, 'released hook did not run')
                    if expect_warning:
                        see(warning)
                    deadline = monotonic() + 0.5
                    while monotonic() < deadline:
                        pump()
                    assert output.count(warning) == int(expect_warning), f'{label}: wrong warning count'
                    if expect_warning:
                        send(b'Follow up')
                        see(next_answer.encode())
                    _, _, next_request = server.requests
                    previous_answer = any(m.get('content') == ANSWER[0]['content']
                                          for m in next_request['messages'] if m['role'] == 'assistant')
                    assert previous_answer == (label != 'tui-after-clear'), f'{label}: wrong history'
                    requests = json.dumps(server.requests)
                    assert WARNING not in requests, f'{label}: warning went to the provider'
                    assert not any(value in requests or value.encode() in output for value in PRIVATE), (
                        f'{label}: hook details leaked')
                finally:
                    released.touch()
                    if proc.poll() is None:
                        proc.kill()
        finally:
            os.close(slave)
            os.close(master)
            server.shutdown()
            thread.join()
    print(f'PASS {label}: tool finished before release; expected warning visibility; no hook details leaked')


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
        for label in ('tui-after-idle', 'tui-after-clear', 'tui-after-switch'):
            verify_tui(binary, root, label)
        sys.exit(not all(results))
