"""Drive a real Hach TUI without submitting the prompt or contacting a provider."""
import os
import shlex
import subprocess
import sys
import tempfile
import time

binary = os.path.abspath(sys.argv[1])
with tempfile.TemporaryDirectory() as home:
    sock = home + '/tmux'
    def tmux(*args):
        return subprocess.check_output(['tmux', '-S', sock, *args], text=True)
    def panel():
        return tmux('capture-pane', '-p').split('Prompt (Active)')[-1]
    def wait_for(test):
        for _ in range(150):
            frame = panel()
            if test(frame):
                return frame
            time.sleep(.04)
        raise AssertionError(frame)
    def keys(*args):
        tmux('send-keys', *args)
    cmd = 'env HOME={} OPENROUTER_API_KEY=unused OPENROUTER_MODEL=test GHCRTS=-N2 {}'.format(shlex.quote(home), shlex.quote(binary))
    tmux('new-session', '-d', '-x', '80', '-y', '24', '-c', home, cmd)
    try:
        wait_for(lambda f: 'Type a task' in f)
        words = ['word'] * 49 + ['taxl']
        keys('-l', ' '.join(words))
        wait_for(lambda f: 'taxl' in f)
        keys('Left', 'BSpace', 'i')
        frame = wait_for(lambda f: 'tail' in f or 'taxi' in f)
        print('50-word correction:', 'tail' if 'tail' in frame else 'taxi')
        print(frame)
        assert 'tail' in frame, 'Caret did not move left'
        keys('-N', '260', 'Left')
        keys('!')
        wait_for(lambda f: '!word' in f)
        keys('-N', '260', 'Right')
        keys('?')
        wait_for(lambda f: 'tail?' in f)
        print('PASS: left and right clamp at both ends; suffix preserved')
    finally:
        tmux('kill-server')
