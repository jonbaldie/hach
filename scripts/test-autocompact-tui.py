#!/usr/bin/env python3
"""Exercise manual compaction through a real TUI and inspect the next request."""
from contextlib import contextmanager
import fcntl
import importlib.util
import json
import os
import pty
import select
import struct
import subprocess
import sys
import tempfile
import termios
import threading
import time
from http.server import ThreadingHTTPServer
from pathlib import Path


spec = importlib.util.spec_from_file_location('wire', Path(__file__).with_name('test-autocompact.py'))
wire = importlib.util.module_from_spec(spec)
spec.loader.exec_module(wire)


class Endpoint(wire.Endpoint):
    def do_GET(self):
        self.send_response(200)
        self.send_header('Content-Length', '11')
        self.end_headers()
        self.wfile.write(b'{"data":[]}')


@contextmanager
def batch_tui(root, binary, replies, args):
    with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        server.requests, server.replies = [], replies + [wire.answer('BATCH-DONE'), wire.answer('FOLLOWUP-DONE')]
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 40, 130, 0, 0))
        env = dict(PATH=os.environ['PATH'], HOME=str(root.parent), CLAUDE_CONFIG_DIR=str(root.parent),
                   TERM='xterm-256color', GHCRTS='-N2', LC_ALL='C.UTF-8')
        cmd = [binary, '--provider', 'openai-compatible', '--model', 'fixture', '--base-url',
               f'http://127.0.0.1:{server.server_port}/v1', '--permission-mode', 'dontAsk', *args, 'check the files']
        try:
            with subprocess.Popen(cmd, cwd=root, env=env, stdin=slave, stdout=slave,
                                  stderr=slave, start_new_session=True) as proc:
                def wait(text):
                    screen = bytearray()
                    deadline = time.monotonic() + 15
                    while text not in screen:
                        assert time.monotonic() < deadline and proc.poll() is None, (text, len(server.requests))
                        if select.select([master], [], [], .1)[0]:
                            screen.extend(os.read(master, 65536))

                def submit(command, expected):
                    os.write(master, command + b'\r')
                    if expected is not None:
                        wait(expected)

                try:
                    wait(b'BATCH-DONE')
                    yield submit, server.requests
                finally:
                    if proc.poll() is None:
                        proc.kill()
        finally:
            os.close(slave)
            os.close(master)
            server.shutdown()
            thread.join()


def follow_up(submit, requests, notice=b'compacted'):
    submit(b'/compact', notice)
    submit(b'follow up', b'FOLLOWUP-DONE')
    return requests[-1]['messages']


def verify(binary, hooks, edges):
    with tempfile.TemporaryDirectory() as d:
        root = Path(d) / "workspace"
        root.mkdir()
        if hooks:
            settings = root / '.hach' / 'settings.json'
            settings.parent.mkdir()
            settings.write_text(json.dumps({'hooks': {'post_tool_use': [{'handler': {
                'type': 'command', 'command': '''printf '%s' '{"additionalContext":"HOOK-RECEIPT"}'; exit 2'''
            }}]}}))
        replies = []
        for label in ('A', 'B'):
            name = f'sample-{label}.txt'
            prefix, suffix = ('x', 'z') if edges else (label, label)
            (root / name).write_text(prefix * 3000 + 'MIDDLE-' + label + suffix * 3000)
            trigger = not edges or label == 'A'
            message, usage = wire.calls('reused-id', total=150000 if trigger else 149999)
            message['content'] = 'Checking ' + label
            message['tool_calls'][0]['function']['arguments'] = json.dumps({'command': 'cat ' + name})
            replies.append((message, usage))
        with batch_tui(root, binary, replies, ['--autocompact', '150k']) as tui:
            results = [m['content'] for m in follow_up(*tui) if m['role'] == 'tool']
            assert len(results) == 2 and 'MIDDLE-A' not in results[0]
            assert ('MIDDLE-B' in results[1]) == edges
            assert edges or ('AAAA' in results[0] and 'BBBB' in results[1])
            assert all(('HOOK-RECEIPT' in result) == hooks for result in results)
    print(f'PASS reused tool IDs on the wire: hook={hooks}, identical excerpt edges={edges}')


def verify_selection(binary, notice, repeat=False):
    ids = [f'read-{i}' for i in range(10)]
    with tempfile.TemporaryDirectory() as d:
        root = Path(d) / "workspace"
        root.mkdir()
        (root / 'sample.txt').write_text('file contents')
        with batch_tui(root, binary, [wire.calls(*ids)], ['--slimline']) as (submit, requests):
            if repeat:
                submit(b'/compact', b'compacted')
            if notice:
                submit(b'/cost', b'Session Cumulative:')
            # A notice between compactions changes the expected pairs only if the second command runs.
            results = wire.matched_tools(follow_up(submit, requests, None if repeat else b'compacted'))
            expected = ids[-2:] if notice else ids[-3:]
            assert list(results) == expected, f'/compact: expected {expected}, sent {list(results)}'
            assert all('file contents' in output for output in results.values())
    print(f'PASS four visible cards select {len(expected)} complete tool pairs, cost notice={notice}, repeat={repeat}')


def verify_small_history(binary, tool_count):
    # Prompt and assistant response add two more cards.
    ids = [f'read-{i}' for i in range(tool_count)]
    with tempfile.TemporaryDirectory() as d:
        root = Path(d)
        (root / 'sample.txt').write_text('file contents')
        with batch_tui(root, binary, [wire.calls(*ids)], ['--slimline']) as (submit, requests):
            before = [message for message in requests[-1]['messages'] if message['role'] != 'system']
            after = [message for message in follow_up(submit, requests) if message['role'] != 'system']
            assert after[:len(before)] == before, f'/compact changed history at {tool_count + 2} cards'
            assert [(m['role'], m.get('content')) for m in after[len(before):]] == [
                ('assistant', 'BATCH-DONE'), ('user', 'follow up')
            ]
    print(f'PASS /compact preserves model history at {tool_count + 2} visible cards')


if __name__ == '__main__':
    exe = Path(sys.argv[1]).resolve()
    for cost_notice in (False, True):
        verify_selection(exe, cost_notice)
    for tool_count in (2, 1):
        verify_small_history(exe, tool_count)
    verify_selection(exe, notice=True, repeat=True)
    verify(exe, hooks=True, edges=False)
    verify(exe, hooks=False, edges=True)
