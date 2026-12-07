#!/usr/bin/env python3
"""Check /diff in a worktree and outside Git through the public TUI."""
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile

Terminal = import_module('repro-tui-scroll').Terminal


def verify(binary, root):
    terminal = Terminal(binary, root, 'http://127.0.0.1:1', 'diff')
    terminal.env.update(LC_ALL='C', GIT_CEILING_DIRECTORIES=str(root))

    def git(*args, check=True):
        return subprocess.run(['git', *args], cwd=terminal.workspace, env=terminal.env,
                              capture_output=True, text=True, timeout=5, check=check)

    assert git('rev-parse', '--show-toplevel', check=False).returncode != 0
    with terminal.open():
        terminal.submit('/diff')
        pane = terminal.wait(lambda p: 'Diff unavailable:' in p.excerpt()
                             or '--output' in p.excerpt(), 'a diff diagnostic')
        lines = [line.strip() for line in pane.transcript if line.strip(' ─')]
        concise = (len(lines) == 1 and 'Diff unavailable:' in lines[0]
                   and 'not a git repository' in lines[0].lower())
        if concise:
            print(lines[0])
        else:
            print(f'FAIL non-repository /diff: {len(lines)} visible transcript lines; '
                  f'Git usage option visible: {"--output" in pane.excerpt()}')

    git('init', '--quiet')
    tracked = terminal.workspace / 'tracked.txt'
    tracked.write_text('before\n', encoding='utf-8')
    git('add', 'tracked.txt')
    git('-c', 'user.name=Fixture', '-c', 'user.email=fixture@example.invalid',
        'commit', '--quiet', '-m', 'Fixture')
    tracked.write_text('after\n', encoding='utf-8')
    with terminal.open():
        terminal.submit('/diff')
        terminal.wait(lambda p: p.shows('Diff against HEAD:', '-before', '+after'),
                      'the tracked file diff')
    print('PASS tracked change: Diff against HEAD: -before / +after')
    return concise


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-diff-') as directory:
        sys.exit(not verify(str(Path(sys.argv[1]).resolve()), Path(directory).resolve()))
