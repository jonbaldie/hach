#!/usr/bin/env python3
"""Check terminal startup and clean failures through the public Hach CLI."""
import fcntl
import os
from pathlib import Path
import pty
import select
import struct
import subprocess
import sys
import tempfile
import termios
import time


def check(binary, home):
    command = [binary, '--provider', 'openai-compatible', '--model', 'fixture',
               '--base-url', 'http://127.0.0.1:1/v1']
    env = dict(PATH=os.environ['PATH'], HOME=home, CLAUDE_CONFIG_DIR=home,
               GHCRTS='-N2', LC_ALL='C.UTF-8')
    master, slave = pty.openpty()
    try:
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 30, 100, 0, 0))
        attrs = termios.tcgetattr(slave)
        result = subprocess.run(command, cwd=home, env=dict(env, TERM='xterm-256color'),
                                stdin=slave, capture_output=True, timeout=5)
        assert (result.returncode, result.stdout, result.stderr) == (
            1, b'', b'The Hach TUI requires a terminal on stdout. Run in a terminal or use --no-tui.\n'
        ), (result.returncode, result.stdout[:120], result.stderr)
        assert termios.tcgetattr(slave) == attrs, 'redirected stdout changed terminal attributes'
        print('PASS: redirected stdout rejected without drawing', flush=True)

        result = subprocess.run(command, cwd=home, env=dict(env, TERM='xterm-256color'),
                                stdin=subprocess.DEVNULL, stdout=slave, stderr=subprocess.PIPE,
                                timeout=5)
        assert (result.returncode, result.stderr) == (
            1, b'The Hach TUI requires a terminal on stdin. Run in a terminal or use --no-tui.\n'
        ), (result.returncode, result.stderr)

        for term in (None, '', 'dumb', 'hach-nonexistent-terminfo'):
            term_env = env if term is None else dict(env, TERM=term)
            result = subprocess.run(command, cwd=home, env=term_env, stdin=slave,
                                    stdout=slave, stderr=subprocess.PIPE, timeout=5)
            assert (result.returncode, result.stderr) == (
                1, b'The Hach TUI requires a usable terminal. Check TERM and retry or use --no-tui.\n'
            ), (term, result.returncode, result.stderr)
            assert termios.tcgetattr(slave) == attrs, (term, 'terminal attributes changed')
            assert not select.select([master], [], [], 0)[0], (term, 'drew to the terminal')
            print(f'PASS: clean startup error with TERM={term!r}', flush=True)

        with subprocess.Popen(command, cwd=home, env=dict(env, TERM='xterm-256color'),
                              stdin=slave, stdout=slave, stderr=subprocess.PIPE,
                              start_new_session=True) as proc:
            try:
                deadline = time.monotonic() + 15
                screen = bytearray()
                while b'Type a task prompt' not in screen:
                    remaining = deadline - time.monotonic()
                    assert remaining > 0 and select.select([master], [], [], remaining)[0], (
                        proc.poll(), bytes(screen[-200:]))
                    screen.extend(os.read(master, 65536))
                os.write(master, b'\x11')
                assert proc.wait(timeout=5) == 0
            finally:
                if proc.poll() is None:
                    proc.kill()
        restored = termios.tcgetattr(slave)
        # Darwin may mark input for reprocessing on return to canonical mode.
        restored[3] &= ~getattr(termios, 'PENDIN', 0)
        attrs[3] &= ~getattr(termios, 'PENDIN', 0)
        assert restored == attrs, 'clean exit changed terminal attributes'
        print('PASS: usable terminal draws and exits cleanly', flush=True)

        result = subprocess.run([binary, '--exec', "printf '%s' headless-ok"], cwd=home, env=env,
                                stdin=subprocess.DEVNULL, capture_output=True, timeout=5)
        assert (result.returncode, result.stdout, result.stderr) == (0, b'headless-ok', b'')
    finally:
        os.close(master)
        os.close(slave)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-tui-startup-') as home:
        check(str(Path(sys.argv[1]).resolve()), home)
