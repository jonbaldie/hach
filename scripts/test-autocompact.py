#!/usr/bin/env python3
"""Exercise autocompaction through Hach's public CLI and inspect the next HTTP request."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Endpoint(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        self.server.requests.append(body)
        if not self.server.replies:
            self.send_error(400, 'Unexpected inference request')
            return
        message, total = self.server.replies.pop(0)
        response = {'choices': [{'message': message, 'finish_reason':
                     'tool_calls' if 'tool_calls' in message else 'stop'}]}
        if total is not None:
            response['usage'] = dict(prompt_tokens=total - 1, completion_tokens=1, total_tokens=total)
        data = json.dumps(response).encode()
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(data)))
        self.end_headers()
        self.wfile.write(data)


def answer(content, total=None):
    return {'role': 'assistant', 'content': content}, total


def calls(*ids, total=None):
    return {'role': 'assistant', 'content': None, 'tool_calls': [
        {'id': i, 'type': 'function', 'function': {'name': 'bash',
         'arguments': json.dumps({'command': 'cat sample.txt'})}} for i in ids]}, total


def matched_tools(messages):
    pending = set()
    outputs = {}
    for m in messages:
        if m['role'] == 'tool':
            i = m['tool_call_id']
            pending.remove(i)
            outputs[i] = m['content']
        else:
            assert not pending, ('dangling calls', pending)
            pending = {c['id'] for c in m.get('tool_calls', [])}
    assert not pending, pending
    return outputs


def run_checks(binary, server):
    with tempfile.TemporaryDirectory(prefix='hach-compact-') as tmp:
        root = Path(tmp) / "workspace"
        root.mkdir()
        env = dict(PATH=os.environ['PATH'], HOME=tmp, CLAUDE_CONFIG_DIR=tmp, GHCRTS='-N2', LC_ALL='C.UTF-8')
        cfg = ['--provider', 'openai-compatible', '--base-url',
               f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture',
               '--permission-mode', 'dontAsk', '--append-system-prompt', 'SYSTEM-ANCHOR', '--slimline']
        sample = 'start-' + 'A' * 3900 + '-MIDDLE-PROOF-' + 'Z' * 3900 + '-end'
        (root / 'sample.txt').write_text(sample)

        def run(prompt, replies, *args, code=0):
            server.requests, server.replies = [], list(replies)
            result = subprocess.run([binary, '-p', *cfg, *args, '--', prompt], env=env, cwd=root,
                                    text=True, capture_output=True, timeout=20)
            assert result.returncode == code, (result.returncode, result.stdout[:400], result.stderr[:400])
            assert not server.replies, 'Hach made fewer requests than expected'
            return result.stdout.strip(), [r['messages'] for r in server.requests]

        settings = root / '.hach' / 'settings.json'
        settings.parent.mkdir()

        def case(label, threshold, usage, shortened, setting=None):
            settings.write_text(json.dumps({} if setting is None else {'auto_compact_limit': setting}))
            # Also report just-below usage on the next turn. Adding usage across turns
            # would compact the saved history even in our negative cases.
            out, req = run('inspect the sample', [calls('first', 'second', total=usage), answer('OK', 149999)], *threshold)
            assert out == 'OK' and len(req) == 2, label
            next_out, resumed = run('what was the answer?', [answer('resumed')], '--continue', *threshold)
            assert next_out == 'resumed' and len(resumed) == 1, label
            for msgs in (req[1], resumed[0]):
                assert msgs[0]['role'] == 'system' and 'SYSTEM-ANCHOR' in msgs[0]['content']
                assert any(m['content'] == 'inspect the sample' for m in msgs if m['role'] == 'user')
                outputs = matched_tools(msgs)
                assert set(outputs) == {'first', 'second'}, outputs.keys()
                for text in outputs.values():
                    assert 'start-' in text and '-end' in text, (label, text[:100])
                    assert ('-MIDDLE-PROOF-' not in text) == shortened, label
            assert any(m['content'] == 'OK' for m in resumed[0])
            print(f'PASS {label}: {len(outputs["second"])} characters per tool result on resume')

        flag = ['--autocompact', '150k']
        case('T-1; cumulative above T', flag, 149999, False)
        case('T exact', flag, 150000, True)
        case('T+1; equals and uppercase', ['--autocompact=150K'], 150001, True)
        case('no reported usage', flag, None, False)
        case('off by default', [], 150001, False)
        case('disabled setting', [], 150000, False, setting=0)
        case('negative setting', [], 150000, False, setting=-1)
        case('settings only', [], 150000, True, setting=150000)
        case('flag overrides lower setting', flag, 149999, False, setting=1)
        case('flag overrides higher setting', flag, 150000, True, setting=200000)
        settings.unlink()

        # No tool outputs to truncate: measure what survives an ordinary dialogue.
        big = 'old-decision-A-' + 'v' * 60000 + '-old-decision-B'
        run('earlier topic', [answer(big)])
        out, _ = run('current intent', [answer('current answer', 150000)], '--continue', *flag)
        assert out == 'current answer'
        _, resumed = run('next turn', [answer('OK')], '--continue', *flag)
        assert len(json.dumps(resumed[0])) < len(big), 'tool-free history did not shrink'
        assert all(any(m['content'] == s for m in resumed[0]) for s in ['current intent', 'current answer', 'next turn'])
        print('PASS text-only compaction survives resume and preserves the current exchange')

        # Small messages can fill a window without an individually large message.
        for i in range(8):
            args = ['--continue'] if i else []
            run(f'topic {i}', [answer(f'decision {i}', 150000)], *flag, *args)
        _, resumed = run('topic 8', [answer('done')], '--continue', *flag)
        users = [m['content'] for m in resumed[0] if m['role'] == 'user']
        assert users[0] == 'topic 0' and users[-2:] == ['topic 7', 'topic 8']
        assert len(users) < 9, users
        print(f'PASS many short turns: {len(users)} user messages on the next request, including first and newest')

        (root / 'sample.txt').write_text('small tool result')
        _, req = run('many short tools', [calls(f'call-{i}', total=150000) for i in range(9)] + [answer('done')], *flag)
        ids = matched_tools(req[-1]).keys()
        assert 5 <= len(ids) < 9 and 'call-8' in ids, ids
        print(f'PASS many short tool batches: {len(ids)} complete pairs on the next request')
        (root / 'sample.txt').write_text(sample)

        # A judge-only high token count must not trigger main-model compaction.
        out, req = run('/goal inspect the sample', [calls('proof', total=149999), answer('verified', 149999),
                       answer(json.dumps({'ok': True, 'reason': 'observed'}), 200000)], *flag)
        assert out == 'verified' and len(req) == 3, out
        _, resumed = run('after goal', [answer('OK')], '--continue', *flag)
        assert '-MIDDLE-PROOF-' in matched_tools(resumed[0])['proof']
        print('PASS goal evaluator usage does not trigger compaction')

        # The judge needs a different view from the next main-model request:
        # the only evidence here is in the omitted middle of a tool result.
        for trigger in ('tool', 'answer'):
            _, req = run('/goal inspect evidence', [calls('receipt', total=150000 if trigger == 'tool' else 149999),
                         answer('checked', 150000), answer('{"ok":true,"reason":"verified"}')], *flag)
            assert '-MIDDLE-PROOF-' in json.dumps(req[2]), f'{trigger}: proof lost before judge'
        print('PASS goal judge sees original tool evidence at either trigger point')

        run('old opening', [answer('old answer')])
        run('/goal keep checking', [answer('not yet'), answer('unreadable verdict')], '--continue', *flag, code=1)
        actual = 'Keep this specific user requirement: ' + 'x' * 3000
        no = [answer('working', 150000), answer('{"ok":false,"reason":"continue"}')]
        _, req = run(actual, no * 4 + [answer('done', 150000), answer('{"ok":true,"reason":"verified"}')],
                     '--continue', *flag)
        _, resumed = run('next task', [answer('ok')], '--continue', *flag)
        for msgs in [req[-2], resumed[0]]:
            assert any(m['role'] == 'user' and m['content'] == actual for m in msgs), 'goal displaced the submitted prompt'
        print('PASS four synthetic goal continuations cannot displace the actual user request')

        run('first task', [calls('old-read', total=150000)], '--max-turns', '1', *flag, code=1)
        _, req = run('second task', [calls(f'new-{i}', total=150000) for i in range(5)] + [answer('done')],
                     '--continue', *flag)
        roles = [m['role'] for m in req[-1]]
        assert ('user', 'user') not in zip(roles, roles[1:]), 'tool eviction created adjacent user turns'
        assert 'old-read' not in matched_tools(req[-1])
        print('PASS interrupted tool-only turn cannot leave adjacent user messages after eviction')

        run('opening', [answer('first answer')])
        for i in range(2):
            run(f'/goal confirm {i}', [answer('confirmed'), answer('{"ok":true,"reason":"verified"}')], '--continue', *flag)
        for i in range(5):
            _, req = run(f'recent {i}', [answer('OK', 150000)], '--continue', *flag)
            roles = [m['role'] for m in req[0]]
            assert ('user', 'user') not in zip(roles, roles[1:]), 'compacted goal notices broke role alternation'
        print('PASS adjacent older goal notices remain valid after turn eviction')

        run('first receipt', [calls('first', total=150000), answer('ok')], *flag)
        _, req = run('second receipt', [calls('second', total=150000), answer('ok')], '--continue')
        outputs = matched_tools(req[1])
        assert '-MIDDLE-PROOF-' not in outputs['first'] and '-MIDDLE-PROOF-' in outputs['second']
        run('enable again', [answer('ok', 150000)], '--continue', *flag)
        _, req = run('inspect receipts', [answer('ok')], '--continue')
        assert '-MIDDLE-PROOF-' not in matched_tools(req[0])['second']
        print('PASS disabling stops new compaction; re-enabling compacts at the next qualifying response')


if __name__ == '__main__':
    with ThreadingHTTPServer(('127.0.0.1', 0), Endpoint) as server:
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            run_checks(str(Path(sys.argv[1]).resolve()), server)
        finally:
            server.shutdown()
            thread.join()
