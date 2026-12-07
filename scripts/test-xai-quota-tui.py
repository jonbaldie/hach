#!/usr/bin/env python3
"""Exercise model recovery, conversation reset, and sign-out in a Grok session."""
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
    mode = root / 'fixture-mode'
    mode.write_text('quota-recovery', encoding='utf-8')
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

    def wait(text, *, absent=False):
        deadline = time.monotonic() + 12
        while True:
            pane = tmux('capture-pane', '-p')
            if (text in pane) != absent:
                return pane
            assert time.monotonic() < deadline, f'Unexpected pane for {text!r}:\n{pane}'
            time.sleep(0.05)

    subprocess.run([binary, 'auth', 'login', 'xai'], check=True, **common)
    try:
        launch = shlex.join([binary, '--provider', 'xai', '--model', 'grok-fixture'])
        tmux('new-session', '-d', '-x', '120', '-y', '32',
             launch + "; printf 'Session exited with %s\\n' \"$?\"; read -r")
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

        mode.write_text('success', encoding='utf-8')
        submit('/new')
        wait('reply using recovered model', absent=True)
        capture = wait('Prompt (Active)')
        assert 'reply using recovered model' not in capture and 'Grok ACP fixture replied' not in capture
        submit('/logout')
        wait('Sign out')
        wait('Grok Build')
        tmux('send-keys', 'Escape')
        wait('Sign out', absent=True)
        submit('reply after cancelling sign-out')
        wait('Grok ACP fixture replied')

        submit('/logout')
        wait('Sign out')
        tmux('send-keys', 'Enter')
        wait('Signed out of Grok Build.')
        wait('Session exited with 0')
        signed_out = subprocess.run([binary, '--provider', 'xai', '--print', 'hello'], **common)
        assert signed_out.returncode == 1 and 'hach auth login xai' in (
            signed_out.stdout + signed_out.stderr), signed_out
    finally:
        tmux('kill-server', check=False)


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-xai-tui-') as tmp:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
    print('PASS: switch Grok models after quota and send the next turn in the same ACP session')
    print('PASS: /new clears the transcript, Esc cancels /logout, and sign-out blocks the next login-required turn')
