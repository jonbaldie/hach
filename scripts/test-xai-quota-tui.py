#!/usr/bin/env python3
"""Switch Grok models in the same authenticated TUI after a quota error."""
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
import time


def verify(binary, root):
    home, workspace = root / 'home', root / 'workspace'
    home.mkdir(mode=0o700)
    workspace.mkdir()
    (root / 'fixture-mode').write_text('quota-recovery', encoding='utf-8')
    fixture = Path(__file__).resolve().parent / 'xai'
    env = {key: os.environ[key] for key in ('PATH', 'LANG', 'LC_ALL', 'TMPDIR') if key in os.environ}
    env.update(HOME=str(home), PATH=f'{fixture}{os.pathsep}{env["PATH"]}',
               XDG_CONFIG_HOME=str(home / '.config'), GHCRTS='-N2', TERM='xterm-256color')
    common = dict(cwd=workspace, env=env, text=True, capture_output=True, timeout=10)

    def tmux(*args, check=True):
        return subprocess.run(['tmux', '-S', str(root / 'sock'), '-f', '/dev/null', '-u', *args],
                              check=check, **common).stdout

    def submit(text):
        tmux('send-keys', '-l', text)
        tmux('send-keys', 'Enter')

    def wait(text):
        deadline = time.monotonic() + 12
        while True:
            pane = tmux('capture-pane', '-p')
            if text in pane:
                return pane
            assert time.monotonic() < deadline, f'Missing {text!r}:\n{pane}'
            time.sleep(0.05)

    subprocess.run([binary, 'auth', 'login', 'xai'], check=True, **common)
    try:
        tmux('new-session', '-d', '-x', '120', '-y', '32',
             shlex.join([binary, '--provider', 'xai', '--model', 'grok-fixture']))
        wait('Prompt (Active)')
        submit('trigger original quota')
        wait('trigger original quota')
        submit('/model grok-fixture-two')
        wait('Wait for the current turn to finish before switching models.')
        (root / 'release-quota').touch()
        wait('Error: Grok subscription quota or rate limit reached.')
        submit('/model grok-fixture-two')
        wait('Model switched to: grok-fixture-two')
        submit('reply using recovered model')
        capture = wait('Grok ACP fixture replied')
        assert 'fixture-credential-must-not-be-printed' not in capture
        entries = [json.loads(line) for line in (root / 'rpc.jsonl').read_text().splitlines()]
        assert [entry['argv'] for entry in entries if 'argv' in entry] == [
            ['login', '--oauth'], ['agent', 'stdio']]
        assert [entry['method'] for entry in entries if 'method' in entry] == [
            'initialize', 'authenticate', 'session/new', 'session/prompt',
            'session/set_model', 'session/prompt']
        if evidence := os.environ.get('HACH_TUI_CAPTURE'):
            Path(evidence).write_text(capture, encoding='utf-8')
    finally:
        tmux('kill-server', check=False)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-xai-tui-') as tmp:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
    print('PASS: switch Grok models after quota and send the next turn in the same ACP session')
