#!/usr/bin/env python3
"""Verify terminal paste against Hach's TUI and a local provider fixture."""
import fcntl
import importlib.util
import os
from pathlib import Path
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

spec = importlib.util.spec_from_file_location('wire', Path(__file__).with_name('test-autocompact.py'))
wire = importlib.util.module_from_spec(spec)
spec.loader.exec_module(wire)


def check(binary, home, server, term, split):
    master, slave = pty.openpty()
    paste_mode = b'\x1b[?2004h'
    draft = 'first-paste\r\n\r\nsecond-paste\n\tthird-paste\rfourth-paste-🍀\r'
    env = dict(PATH=os.environ['PATH'], HOME=home, CLAUDE_CONFIG_DIR=home,
               TERM=term, GHCRTS='-N2', LC_ALL='C.UTF-8')
    try:
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
        command = [binary, '--provider', 'openai-compatible', '--model', 'fixture', '--base-url',
                   f'http://127.0.0.1:{server.server_port}/v1', '--permission-mode', 'dontAsk']
        with subprocess.Popen(command, cwd=home, env=env, stdin=slave, stdout=slave,
                              stderr=slave, start_new_session=True) as proc:
            screen = bytearray()

            def read_output(timeout):
                if select.select([master], [], [], timeout)[0]:
                    screen.extend(os.read(master, 65536))

            def wait(text):
                deadline = time.monotonic() + 15
                while text not in screen:
                    assert time.monotonic() < deadline, (text, screen[-2000:])
                    read_output(.1)

            try:
                wait(b'Type a task prompt')
                bracketed = paste_mode in screen
                if term == 'xterm-256color' and not split and bracketed:
                    os.write(master, b'/model\r')
                    wait(b'Enter select')
                    os.write(master, b'\x1b[200~fixture-model-id\x1b[201~')
                    wait(b'fixture-model-id')
                    screen.clear()
                    os.write(master, b'\x1b')
                    wait(b'Type a task prompt')

                os.write(master, b'prefix suffix' + b'\x1b[D' * 6)
                wait(b'prefix suffix')
                payload = draft.encode('utf-8')
                if bracketed:
                    payload = b'\x1b[200~' + payload + b'\x1b[201~'
                else:
                    payload = payload.replace(b'\r\n', b'\r').replace(b'\n', b'\r')
                if split == 'start' and bracketed:
                    os.write(master, payload[:5])
                    time.sleep(.2)
                    os.write(master, payload[5:])
                elif split == 'escape' and bracketed:
                    os.write(master, b'\x1b' + payload[:2])
                    time.sleep(.2)
                    os.write(master, payload[2:])
                elif split == 'end' and bracketed:
                    os.write(master, payload[:-3])
                    time.sleep(.2)
                    os.write(master, payload[-3:])
                else:
                    os.write(master, payload)
                wait(b'fourth-paste-')
                if bracketed:
                    wait(b'    third-paste')
                read_output(.25)
                assert not server.requests, f'{len(server.requests)} provider requests before Enter'
                assert bracketed, 'terminal did not enable bracketed paste'
                os.write(master, b'edited-\nnext-')
                wait(b'next-suffix')
                assert not server.requests, 'Ctrl+J submitted the draft'
                os.write(master, b'\r')
                wait(b'PASTE-RECEIVED')
                expected = 'prefix first-paste\n\nsecond-paste\n\tthird-paste\nfourth-paste-🍀\nedited-\nnext-suffix'
                actual = [[m['content'] for m in req['messages'] if m['role'] == 'user'] for req in server.requests]
                assert actual == [[expected]], actual
                os.write(master, b'\x11')
                wait(b'\x1b[?2004l')
                assert proc.wait(timeout=5) == 0
                print(f'PASS {term} ({split or "single write"}): multiline paste remains editable and Enter sends one exact prompt')
            finally:
                if proc.poll() is None:
                    proc.kill()
    finally:
        os.close(master)
        os.close(slave)


def verify(binary, term, split=None):
    with tempfile.TemporaryDirectory() as home, ThreadingHTTPServer(('127.0.0.1', 0), wire.Endpoint) as server:
        server.requests = []
        server.replies = [wire.answer('PASTE-RECEIVED')] * 12
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            check(binary, home, server, term, split)
        finally:
            server.shutdown()
            thread.join()


if __name__ == '__main__':
    binary = os.path.abspath(sys.argv[1])
    if len(sys.argv) > 2:
        verify(binary, 'xterm-256color', sys.argv[2])
    else:
        verify(binary, 'xterm-256color')
        verify(binary, 'vt100')
        verify(binary, 'xterm-256color', 'start')
        verify(binary, 'xterm-256color', 'end')
        verify(binary, 'xterm-256color', 'escape')
