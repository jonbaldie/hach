"""Compare the public CLI and ACP client identity to the candidate package."""
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile


ROOT = Path(__file__).resolve().parent.parent


def verify(binary, root):
    version, = re.findall(r'(?im)^version[ \t]*:[ \t]*(\S+)[ \t]*$',
                          (ROOT / 'hach.cabal').read_text())
    home = root / 'home'
    home.mkdir(mode=0o700)
    (root / 'fixture-mode').write_text('success')
    env = dict(PATH=f'{ROOT / "scripts/xai"}{os.pathsep}{os.environ["PATH"]}',
               HOME=str(home), XDG_CONFIG_HOME=str(home / '.config'), GHCRTS='-N2')

    def run(*args):
        result = subprocess.run([binary, *args], cwd=root, env=env, stdin=subprocess.DEVNULL,
                                capture_output=True, text=True, timeout=30)
        assert result.returncode == 0, (args, result.stderr)
        return result.stdout

    output = run('--version')
    assert output == f'hach {version}\n', (version, output)
    run('auth', 'login', 'xai')
    run('auth', 'models', 'xai')
    requests = [json.loads(line) for line in (root / 'rpc.jsonl').read_text().splitlines()]
    clients = [r['params']['clientInfo'] for r in requests if r.get('method') == 'initialize']
    assert clients == [{'name': 'hach', 'version': version}], clients


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-version-') as tmp:
        verify(Path(sys.argv[1]).resolve(), Path(tmp).resolve())
    print('PASS: CLI and ACP clientInfo report the candidate Cabal version.')
