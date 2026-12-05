"""Drive the tmux pane shown in the iTerm2 window. Usage: drive.py type TEXT | key K... | wait REGEX [secs] | cap NAME"""
import re, subprocess as s, sys, time
from pathlib import Path
E = Path(__file__).resolve().parent
W = (E / 'workspace.path').read_text().strip()
T = ['tmux', '-L', 'hach-et-iterm']

def cap():
    t = s.check_output(T + ['capture-pane', '-p', '-t', 'demo'], text=True)
    t = t.replace(str(Path.home()), '~').replace(W, '/demo').replace('/private/demo', '/demo')
    return re.sub(r'sk-[\w-]+', '[redacted]', t)

op, args = sys.argv[1], sys.argv[2:]
if op == 'type':
    for ch in args[0]:
        s.run(T + ['send-keys', '-t', 'demo', '-l', ch]); time.sleep(0.035)
elif op == 'key':
    for k in args: s.run(T + ['send-keys', '-t', 'demo', k]); time.sleep(0.3)
elif op == 'wait':
    pat, secs = re.compile(args[0], re.S), float(args[1]) if len(args) > 1 else 120
    end = time.time() + secs
    while time.time() < end:
        t = cap()
        if pat.search(t): print(t); sys.exit(0)
        time.sleep(1)
    print(cap()); print('TIMEOUT waiting for', args[0]); sys.exit(1)
elif op == 'cap':
    t = cap(); (E / 'text' / f'{args[0]}.txt').write_text(t); print(t)
