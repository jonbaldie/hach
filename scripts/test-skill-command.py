#!/usr/bin/env python3
"""Check Skill dynamic-context commands through the public CLI."""
import json
import os
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer

Endpoint = import_module('test-autocompact').Endpoint


def run_case(binary, name, command, expected, timeout=15):
    with tempfile.TemporaryDirectory(prefix='hach-skill-', dir=Path.cwd()) as tmp:
        root = Path(tmp)
        home = root / 'home'
        skill = root / '.claude' / 'skills' / 'report'
        home.mkdir()
        skill.mkdir(parents=True)
        (skill / 'SKILL.md').write_text(f'---\nname: report\ndescription: Report fixture\n---\n!{command}\n',
                                       encoding='utf-8')
        (root / 'report.txt').write_text('record\n' * 12000, encoding='utf-8')
        env = dict(PATH=os.environ['PATH'], HOME=str(home), CLAUDE_CONFIG_DIR=str(home),
                   XDG_CONFIG_HOME=str(home / 'config'), TMPDIR=tmp, GHCRTS='-N2', LC_ALL='C.UTF-8')
        with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
            server.requests = []
            server.replies = [
                ({'role': 'assistant', 'content': None, 'tool_calls': [
                    {'id': 'report', 'type': 'function', 'function': {
                        'name': 'Skill', 'arguments': json.dumps({'name': 'report'})}}]}, None),
                ({'role': 'assistant', 'content': 'Report checked.'}, None),
            ]
            thread = threading.Thread(target=server.serve_forever, daemon=True)
            thread.start()
            try:
                run = subprocess.run([binary, '-p', '--extended', '--provider', 'openai-compatible',
                                      '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                                      '--model', 'fixture', '--permission-mode', 'bypassPermissions',
                                      'Load the report skill.'], cwd=root, env=env,
                                     capture_output=True, text=True, timeout=timeout)
            except subprocess.TimeoutExpired:
                print(f'FAIL #507 {name}: CLI did not resume within {timeout}s; requests={len(server.requests)}')
                return False
            finally:
                server.shutdown()
                thread.join()
        if run.returncode != 0 or run.stdout.strip() != 'Report checked.' or len(server.requests) != 2:
            print(f'FAIL #507 {name}: CLI exit={run.returncode}; requests={len(server.requests)}')
            return False
        output, = [m['content'] for m in server.requests[-1]['messages']
                   if m['role'] == 'tool' and m['tool_call_id'] == 'report']
        is_error = output.startswith('Error:')
        passed = expected in output and is_error == (name != 'normal command')
        print(f'{"PASS" if passed else "FAIL"} #507 {name}: expected result={passed}; error={is_error}; requests=2')
        return passed


if __name__ == '__main__':
    binary = str(Path(sys.argv[1]).resolve())
    cases = [
        ('normal command', "printf 'REPORT-READY\\n'", 'REPORT-READY'),
        ('output limit', 'cat report.txt', 'output exceeded 64 KiB'),
        ('timeout', 'sleep 16', 'timed out after 10 seconds'),
    ]
    sys.exit(0 if all([run_case(binary, *case) for case in cases]) else 1)
