#!/usr/bin/env python3
"""Measure key-to-pane redraw through Hach's public TUI in tmux."""
import argparse
import json
import os
import select
import statistics
import subprocess
import tempfile
import time
from pathlib import Path


class Terminal:
    def __init__(self, binary, work, rts_stats):
        env = {k: os.environ[k] for k in ('PATH', 'LANG', 'LC_ALL', 'TMPDIR') if k in os.environ}
        env.update(HOME=str(work.parent), XDG_CACHE_HOME=str(work / 'cache'),
                   CLAUDE_CONFIG_DIR=str(work / 'config'), OPENROUTER_API_KEY='fixture',
                   TERM='xterm-256color')
        self.tmux = ['tmux', '-S', str(work.parent / 'tmux.sock'), '-f', '/dev/null', '-u']
        self.proc = subprocess.Popen(
            [*self.tmux, '-C', 'new-session', '-x', '90', '-y', '24',
             '/usr/bin/env', 'GHCRTS=-N2', str(binary), '--provider', 'openrouter', '--base-url', 'http://127.0.0.1:1/v1',
             '--model', 'fixture', *rts_stats], cwd=work, env=env, stdin=subprocess.PIPE,
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, bufsize=0)
        self.pending = bytearray()
        self.env = env

    def close(self):
        subprocess.run([*self.tmux, 'kill-server'], env=self.env, capture_output=True, timeout=5)
        self.proc.communicate(timeout=5)

    def line(self, deadline):
        fd = self.proc.stdout.fileno()
        while b'\n' not in self.pending:
            if not select.select([fd], [], [], max(0, deadline - time.monotonic()))[0]:
                raise TimeoutError('tmux control response timed out')
            chunk = os.read(fd, 65536)
            if not chunk:
                raise RuntimeError(f'tmux exited: {self.pending!r}')
            self.pending.extend(chunk)
        end = self.pending.index(b'\n')
        line = bytes(self.pending[:end])
        del self.pending[:end + 1]
        return line

    def response(self):
        deadline = time.monotonic() + 8
        line = self.line(deadline)
        while not line.startswith(b'%begin '):
            if line.startswith((b'%exit', b'error ', b'failed ')):
                raise RuntimeError(line)
            line = self.line(deadline)
        output = []
        while True:
            line = self.line(deadline)
            if line.startswith(b'%end '):
                return '\n'.join(output)
            if line.startswith(b'%error '):
                raise RuntimeError('\n'.join(output))
            output.append(line.decode())

    def command(self, command):
        self.proc.stdin.write((command + '\n').encode())
        return self.response()

    def wait(self, matches, description, timeout=45, interval=0):
        deadline = time.monotonic() + timeout
        while True:
            pane = self.command('capture-pane -p')
            if matches(pane):
                return pane
            if time.monotonic() >= deadline:
                raise TimeoutError(f'{description}\n{pane}')
            if interval:
                time.sleep(interval)

    def key(self, *keys):
        return self.command('send-keys ' + ' '.join(keys))

    def prompt(self, expected, timeout=45):
        return self.wait(lambda pane: any(row.strip() == ('❯ ' + expected).rstrip()
                                          for row in pane.splitlines()), repr(expected), timeout)

    def timed(self, key, expected):
        start = time.perf_counter_ns()
        self.key(key)
        self.prompt(expected)
        return (time.perf_counter_ns() - start) / 1e6

    def cursor(self):
        return tuple(map(int, self.command('display-message -p "#{cursor_x} #{cursor_y}"').split()))

    def quit(self):
        self.key('C-q')
        deadline = time.monotonic() + 8
        while not self.command('display-message -p "#{pane_dead}"').startswith('1'):
            if time.monotonic() >= deadline:
                raise TimeoutError('Hach did not exit')
        assert self.command('display-message -p "#{pane_dead_status}"') == '0'


def run(binary, count, pairs, rts_stats, seed_only):
    with tempfile.TemporaryDirectory(prefix='h401-') as directory:
        work = Path(directory) / "workspace"
        work.mkdir()
        terminal = Terminal(binary, work, rts_stats)
        try:
            terminal.response()
            terminal.command('refresh-client -f no-output')
            terminal.command('set-option remain-on-exit on')
            terminal.wait(lambda pane: 'Prompt (Active)' in pane, 'startup')
            terminal.prompt('Type a task prompt…')
            terminal.key('Up', 'Down')
            terminal.prompt('Type a task prompt…')
            seed = work / 'seed'
            seed.write_bytes(b'/model oldest\r' + b'/clear\r' * (count - 4)
                             + b'/model olderx\r/model newest\r/clear\r')
            terminal.command(f'load-buffer -b seed "{seed}"')
            terminal.command('paste-buffer -r -d -b seed')
            terminal.key('F1')
            terminal.wait(lambda pane: 'Agent Keyboard Guide' in pane, 'seed input barrier', 180, interval=0.025)
            terminal.key('F1')
            terminal.prompt('Type a task prompt…')
            terminal.key('a', 'b', 'c', 'd')
            terminal.prompt('abcd')
            end_x, row = terminal.cursor()
            caret = (end_x - 2, row)
            terminal.key('Left', 'Left')
            deadline = time.monotonic() + 8
            while terminal.cursor() != caret:
                if time.monotonic() >= deadline:
                    raise TimeoutError('draft caret did not move left twice')
            terminal.key('Down')
            terminal.prompt('abcd')
            assert terminal.cursor() == caret
            if seed_only:
                terminal.quit()
                return dict(count=count, seed_only=True)
            first = terminal.timed('Up', '/clear')
            terminal.key('Up')
            terminal.prompt('/model newest')
            up, down = [], []
            for _ in range(pairs + 1):
                up.append(terminal.timed('Up', '/model olderx'))
                down.append(terminal.timed('Down', '/model newest'))
            if count == 6:
                for expected in ['/model olderx', '/clear', '/clear', '/model oldest', '/model oldest']:
                    terminal.key('Up')
                    terminal.prompt(expected)
                for expected in ['/clear', '/clear', '/model olderx', '/model newest']:
                    terminal.key('Down')
                    terminal.prompt(expected)
            terminal.key('Down')
            terminal.prompt('/clear')
            terminal.key('Down')
            terminal.prompt('abcd')
            assert terminal.cursor() == caret
            terminal.key('X')
            terminal.prompt('abXcd')
            terminal.quit()
            return dict(count=count, first=first, up=up[1:], down=down[1:])
        finally:
            terminal.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('binaries', nargs='+', type=lambda p: Path(os.path.abspath(p)))
    parser.add_argument('--counts', nargs='+', type=int, default=[6, 100, 1000, 4000])
    parser.add_argument('--trials', type=int, default=5)
    parser.add_argument('--pairs', type=int, default=12)
    parser.add_argument('--seed-only', action='store_true', help='quit before recall for an RTS allocation control')
    parser.add_argument('--rts-stats', type=Path)
    args = parser.parse_args()
    if min(args.counts) < 4 or args.trials < 1 or args.pairs < 1:
        parser.error('use counts >= 4 and positive trial and pair counts')
    results = []
    for trial in range(args.trials):
        for count in args.counts:
            for binary in args.binaries:
                rts_stats = []
                if args.rts_stats:
                    args.rts_stats.mkdir(exist_ok=True)
                    path = args.rts_stats / f'{binary.name}-{count}-{trial + 1}.txt'
                    rts_stats = ['+RTS', f'-s{path.resolve()}', '-RTS']
                row = dict(binary=str(binary), trial=trial + 1,
                           **run(binary, count, args.pairs, rts_stats, args.seed_only))
                print(json.dumps(row), flush=True)
                results.append(row)
    if args.seed_only:
        return
    for count in args.counts:
        for binary in args.binaries:
            rows = [r for r in results if r['count'] == count and r['binary'] == str(binary)]
            for key in ('first', 'up', 'down'):
                values = [r[key] if key == 'first' else statistics.median(r[key]) for r in rows]
                print(count, binary.name, key, 'median/min/max ms',
                      *(round(f(values), 3) for f in (statistics.median, min, max)))


if __name__ == '__main__':
    main()
