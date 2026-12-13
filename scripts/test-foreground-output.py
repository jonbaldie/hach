#!/usr/bin/env python3
"""Check shell timeout snapshots, temporary spill files on resume, and --exec diagnostics."""
import json
import os
from importlib import import_module
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer

wire = import_module('test-autocompact')


def legacy_session(root):
    # Older Hach versions saved summaries without a lifetime notice.
    transcript, = (root / '.hach' / 'sessions').glob('*/*.jsonl')
    records = [json.loads(line) for line in transcript.read_text().splitlines()]
    for record in records:
        if record.get('tool_call_id') in ('report', 'temporary'):
            record['content'] = ''.join(line for line in record['content'].splitlines(keepends=True)
                                        if not line.startswith('Temporary file:'))
    transcript.write_text(''.join(json.dumps(record) + '\n' for record in records))
    return {r['tool_call_id']: r['content'] for r in records if r['role'] == 'tool'}


def check(binary, root):
    env = dict(PATH=os.environ['PATH'], HOME=str(root), CLAUDE_CONFIG_DIR=str(root),
               XDG_CONFIG_HOME=str(root / 'config'), TMPDIR=str(root), GHCRTS='-N2', LC_ALL='C.UTF-8')
    workspace = root / 'workspace'
    workspace.mkdir()
    report = (b'REPORT-START\n' + (b'a' * 59 + b'\n') * 3400 + b'OMITTED-MIDDLE\n'
              + (b'z' * 59 + b'\n') * 7500 + b'REPORT-END\n')
    (workspace / 'report.txt').write_bytes(report)

    def command(cid, **args):
        return {'id': cid, 'type': 'function', 'function': {
            'name': 'run_command', 'arguments': json.dumps(args)}}

    with ThreadingHTTPServer(('127.0.0.1', 0), wire.Endpoint) as server:
        def submit(*args, profile='--extended'):
            run = subprocess.run([binary, '-p', profile, '--provider', 'openai-compatible',
                                  '--base-url', f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture',
                                  '--permission-mode', 'bypassPermissions', *args, 'Read the report.'],
                                 cwd=workspace, env=env, capture_output=True, text=True, timeout=10)
            assert run.returncode == 0, (run.stderr, run.stdout)
            assert run.stdout.strip() == 'Report checked.'
            return wire.matched_tools(server.requests[-1]['messages'])

        server.requests = []
        calls = [command('report', command='cat report.txt; printf "report warning\\n" >&2; exit 4'),
                 command('temporary', command='head -n 200 report.txt'),
                 command('timeout', command='echo ran >> runs; cat report.txt; cat warning >&2; sleep 5', timeout=1)]
        (workspace / 'warning').write_text('PARTIAL-STDERR\nFull output saved to: not-a-log\n')
        server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': calls}, None)]
        server.replies.extend(wire.answer('Report checked.') for _ in range(4))
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            results = submit()
            assert len(server.requests) == 2
            for cid in ('report', 'temporary'):
                path, = [Path(line.split(': ', 1)[1]) for line in results[cid].splitlines()
                         if line.startswith(('Captured output saved to: ', 'Full output saved to: '))]
                assert root in path.parents
                if cid == 'report':
                    saved = path.read_bytes()
                path.unlink()
            resumed = submit('--continue')
            legacy = legacy_session(root)
            assert 'Temporary file:' not in legacy['report']
            assert 'Full output saved to: not-a-log' in legacy['timeout']
            for profile, name in [('--extended', 'run_command'), ('--slimline', 'bash')]:
                assert submit('--continue', profile=profile) == legacy, 'rewrote historical tool results'
                tools = [t['function'] for t in server.requests[-1]['tools']]
                description, = [t['description'] for t in tools if t['name'] == name]
                assert 'temporary' in description and 'expired' in description, 'missing legacy log guidance'
            print('PASS: both tool profiles explain expired logs without changing legacy results')
        finally:
            server.shutdown()
            thread.join()
    output = results['report']
    discarded = len(report) - 512 * 1024
    notice = f'Output capture limit reached: discarded {discarded} bytes from STDOUT'
    assert notice in output and 'Exit Code: 4' in output, 'Missing truncation notice or exit status'
    assert 'Full output saved to:' not in output
    assert len(saved) < len(report) and b'OMITTED-MIDDLE' not in saved
    for marker in (b'REPORT-START', b'REPORT-END', b'report warning'):
        assert marker in saved
    print(f'PASS: run_command retained bounded head and tail; discarded {discarded} bytes')

    assert (workspace / 'runs').read_text() == 'ran\n'
    partial = results['timeout']
    assert partial.startswith('Error: Command timed out') and 'Exit Code:' not in partial
    assert len(partial) < 4500 and 'OMITTED-MIDDLE' not in partial
    for marker in ('REPORT-START', 'REPORT-END', 'PARTIAL-STDERR', 'Partial output'):
        assert marker in partial, f'timeout lost {marker}'
    print('PASS: timeout retained bounded partial stdout and stderr without repeating the command')
    for cid in ('report', 'temporary'):
        assert 'REPORT-START' in resumed[cid]
        assert 'Temporary file' in resumed[cid] and 'may expire' in resumed[cid], 'unqualified temporary path on resume'
    print('PASS: resumed summaries identify temporary files and retain excerpts after cleanup')

    with subprocess.Popen([binary, '--exec-timeout=1', '--exec', 'sleep 3'], cwd=workspace,
                          env=env, stderr=subprocess.PIPE) as proc:
        proc.stderr.close()
        try:
            assert proc.wait(timeout=6) == 1, '--exec should return failure with no stderr reader'
        finally:
            if proc.poll() is None:
                proc.terminate()
    print('PASS: --exec timeout returns status 1 even with no stderr reader')


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-foreground-') as tmp:
        check(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
