#!/usr/bin/env python3
"""Check Skill dynamic-context commands through the public CLI."""
import json
import os
from importlib import import_module
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import threading
import time
from http.server import ThreadingHTTPServer

Endpoint = import_module('test-autocompact').Endpoint


def group_running(group):
    rows = subprocess.check_output(['ps', '-axo', 'pgid=,stat='], text=True).splitlines()
    return any(pgid == str(group) and not state.startswith('Z')
               for pgid, state in (row.split() for row in rows))


def check_sigterm(run, root):
    pids = root / 'pids'
    deadline = time.monotonic() + 5
    while run.poll() is None and time.monotonic() < deadline:
        fields = pids.read_text().split() if pids.exists() else []
        if len(fields) == 2:
            break
        time.sleep(0.02)
    else:
        print('FAIL #507 SIGTERM: Skill shell and sleep did not start')
        return False

    group, child = map(int, fields)
    assert os.getpgid(group) == group == os.getpgid(child), 'Expected sleep in the Skill shell group'
    try:
        run.terminate()
        run.communicate(timeout=4)
        deadline = time.monotonic() + 2
        running = group_running(group)
        while running and time.monotonic() < deadline:
            time.sleep(0.02)
            running = group_running(group)
        passed = run.returncode == -signal.SIGTERM and not running
        print(f'{"PASS" if passed else "FAIL"} #507 SIGTERM: exit={run.returncode}; group_running={running}')
        return passed
    finally:
        if group_running(group):
            try:
                os.killpg(group, signal.SIGKILL)
            except ProcessLookupError:
                pass


def run_case(binary, name, command, expected, *, sigterm=False, timeout=15):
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
            args = [binary, '-p', '--extended', '--provider', 'openai-compatible',
                    '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                    '--model', 'fixture', '--permission-mode', 'bypassPermissions',
                    'Load the report skill.']
            try:
                with subprocess.Popen(args, cwd=root, env=env, stdout=subprocess.PIPE,
                                      stderr=subprocess.PIPE, text=True) as run:
                    try:
                        if sigterm:
                            return check_sigterm(run, root)
                        stdout, _ = run.communicate(timeout=timeout)
                    finally:
                        if run.poll() is None:
                            run.kill()
            except subprocess.TimeoutExpired:
                print(f'FAIL #507 {name}: CLI did not exit; requests={len(server.requests)}')
                return False
            finally:
                server.shutdown()
                thread.join()
        if run.returncode != 0 or stdout.strip() != 'Report checked.' or len(server.requests) != 2:
            print(f'FAIL #507 {name}: CLI exit={run.returncode}; requests={len(server.requests)}')
            return False
        output, = [m['content'] for m in server.requests[-1]['messages']
                   if m['role'] == 'tool' and m['tool_call_id'] == 'report']
        is_error = output.startswith('Error:')
        passed = output == expected
        print(f'{"PASS" if passed else "FAIL"} #507 {name}: expected result={passed}; error={is_error}; requests=2')
        return passed


if __name__ == '__main__':
    binary = str(Path(sys.argv[1]).resolve())
    sigterm = run_case(binary, 'SIGTERM', 'sleep 16 & printf "%s %s\\n" "$$" "$!" > pids; wait',
                       None, sigterm=True)
    cases = [
        ('normal command', "printf 'REPORT-READY\\n'", "Skill 'report' content:\nREPORT-READY\n"),
        ('output limit', 'cat report.txt', "Error: Skill 'report': Skill command output exceeded 64 KiB."),
        ('timeout', 'sleep 16', "Error: Skill 'report': Skill command timed out after 10 seconds."),
    ]
    results = [run_case(binary, *case) for case in cases]
    sys.exit(0 if sigterm and all(results) else 1)
