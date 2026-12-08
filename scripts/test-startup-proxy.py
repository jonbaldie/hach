"""Check that startup and update report proxy errors without the supplied value."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def verify(binary, root):
    proxy = 'https://proxy-fixture@127.0.0.1:9'
    env = {'PATH': os.defpath, 'HOME': str(root), 'GHCRTS': '-N2', 'HTTPS_PROXY': proxy}
    common = ['--print', '--output-format', 'json']
    http = ['--provider', 'openai-compatible', '--base-url', 'http://127.0.0.1:9/v1', '--model', 'fixture']
    passed = True
    for label, provider in [('ACP', ['--provider', 'xai']), ('HTTP', http)]:
        result = subprocess.run([binary, *common, *provider, 'hello'], cwd=root, env=env,
                                stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=8)
        try:
            error = json.loads(result.stdout)['error']
        except (ValueError, KeyError, TypeError):
            error = ''
        diagnostic = isinstance(error, str) and 'Configuration error' in error and 'proxy' in error.lower()
        disclosed = 'proxy-fixture' in result.stdout + result.stderr
        ok = result.returncode == 1 and diagnostic and not disclosed and not result.stderr
        print(f'{"PASS" if ok else "FAIL"} {label}: exit={result.returncode}; '
              f'JSON proxy error={diagnostic}; proxy value disclosed={disclosed}')
        passed &= ok

    result = subprocess.run([binary, 'update'], cwd=root, env=env,
                            stdin=subprocess.DEVNULL, capture_output=True, text=True, timeout=8)
    diagnostic = 'Could not update Hach.' in result.stderr and 'Check your proxy settings.' in result.stderr
    disclosed = 'proxy-fixture' in result.stdout + result.stderr
    ok = result.returncode == 1 and diagnostic and not disclosed and not result.stdout
    print(f'{"PASS" if ok else "FAIL"} update: exit={result.returncode}; '
          f'proxy error on stderr={diagnostic}; proxy value disclosed={disclosed}')
    return passed and ok


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-startup-proxy-') as tmp:
        ok = verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
    sys.exit(not ok)
