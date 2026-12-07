"""Check local-only and workspace-dependent CLI intents after the cwd is removed."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def verify(binary, root):
    env = {key: os.environ[key] for key in ('PATH', 'LANG', 'LC_ALL', 'TMPDIR') if key in os.environ}
    env.update(HOME=str(root), GHCRTS='-N2')
    cwd = root / 'workspace'

    def run(*args):
        cwd.mkdir()

        def remove_cwd():
            os.chdir(cwd)
            cwd.rmdir()

        return subprocess.run([binary, *args], env=env, preexec_fn=remove_cwd,
                              stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=10)

    failures = []
    for flag, expected in [('--version', 'hach '), ('--help', 'Usage:')]:
        result = run(flag)
        passed = result.returncode == 0 and expected in result.stdout and not result.stderr
        print(f'{"PASS" if passed else "FAIL"} {flag}: exit={result.returncode}; expected output={expected in result.stdout}')
        if not passed:
            failures.append(flag)

    result = run('--print', '--output-format', 'json', 'hello')
    try:
        error = json.loads(result.stdout)['error']
    except (ValueError, KeyError, TypeError):
        error = ''
    passed = result.returncode != 0 and 'working directory' in error.lower() and not result.stderr
    print(f'{"PASS" if passed else "FAIL"} --print: exit={result.returncode}; '
          f'cwd error in JSON={"working directory" in error.lower()}; '
          f'uncaught exception={"Uncaught exception" in result.stderr}')
    if not passed:
        failures.append('--print')
    for label, args in [('--exec', ['--exec', 'printf hello']),
                        ('auth models', ['auth', 'models', 'xai'])]:
        result = run(*args)
        clean = 'working directory' in result.stderr.lower() and 'Uncaught exception' not in result.stderr
        passed = result.returncode != 0 and not result.stdout and clean
        print(f'{"PASS" if passed else "FAIL"} {label}: exit={result.returncode}; clean cwd error={clean}')
        if not passed:
            failures.append(label)
    if failures:
        sys.exit('Failed intents: ' + ', '.join(failures))


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-cwd-') as tmp:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
