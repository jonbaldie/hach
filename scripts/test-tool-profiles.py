#!/usr/bin/env python3
"""Check the CLI's profile switch against requests captured before the switch."""
import hashlib
import json
import os
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import unittest
from http.server import ThreadingHTTPServer

Endpoint = import_module('test-autocompact').Endpoint
GOLDEN = Path(__file__).with_name('fixtures') / 'tool-profiles.json'


def capture(binary, flags):
    with tempfile.TemporaryDirectory(prefix='hach-profiles-') as directory:
        root = Path(directory)
        workspace, home = root / 'workspace', root / 'home'
        workspace.mkdir()
        home.mkdir()
        (workspace / 'AGENTS.md').write_text('PROJECT-CANARY: use the orchard ledger.\n', encoding='utf-8')
        env = dict(PATH=os.environ['PATH'], HOME=str(home), CLAUDE_CONFIG_DIR=str(home),
                   XDG_CONFIG_HOME=str(home / 'config'), GHCRTS='-N2', LC_ALL='C.UTF-8')
        with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
            server.requests = []
            server.replies = [({'role': 'assistant', 'content': 'Profile observed.'}, None)]
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                run = subprocess.run([binary, '--print', '--provider', 'openai-compatible',
                                      '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                                      '--model', 'fixture', '--append-system-prompt', 'APPENDED-CANARY',
                                      *flags, 'profile probe'], cwd=workspace, env=env,
                                     capture_output=True, text=True, encoding='utf-8', timeout=20)
            finally:
                server.shutdown()
                thread.join()
        return {
            'exit': run.returncode, 'stdout': run.stdout, 'stderr': run.stderr,
            'requests': [{
                'messages': request['messages'],
                'tools': [tool['function']['name'] for tool in request.get('tools', [])],
                'tool_definitions_sha256': hashlib.sha256(json.dumps(
                    request.get('tools', []), sort_keys=True, separators=(',', ':')).encode('utf-8')).hexdigest(),
            } for request in server.requests],
        }


class ToolProfiles(unittest.TestCase):
    maxDiff = None

    def test_profile_goldens(self):
        goldens = json.loads(GOLDEN.read_text(encoding='utf-8'))
        for flags, profile in [((), 'slimline'), (('--slimline',), 'slimline'), (('--extended',), 'extended')]:
            with self.subTest(flags=flags, profile=profile):
                self.assertEqual(capture(BINARY, flags), goldens[profile])


if __name__ == '__main__':
    BINARY = str(Path(sys.argv.pop(1)).resolve())
    unittest.main(verbosity=2)
