import json
import os
import subprocess
import sys
import tempfile
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Thread


def tool(cid, name, args):
    return dict(id=cid, type='function', function=dict(name=name, arguments=json.dumps(args)))


first = tool('active-first', 'critic', {'focus': 'FIRST-SCOPE'})
read = tool('reading', 'read_file', {'path': 'evidence.txt'})
second = tool('active-second', 'critic', {'focus': 'SECOND-SCOPE'})


def assistant(content, *calls):
    return dict(role='assistant', content=content, **({'tool_calls': calls} if calls else {}))


primary_replies = iter((assistant(None, first), assistant('CURRENT-CLAIM', read, second),
                        assistant('Review complete.'), assistant('Resumed.')))
review_replies = iter(('FIRST-REVIEW-RESULT', 'SECOND-REVIEW-RESULT'))
primary, reviews = [], []


class Fixture(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def reply(self, payload):
        body = json.dumps(payload).encode()
        self.send_response(200)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        self.reply({'data': [{'id': 'critic-model'}, {'id': 'primary-model'}]})

    def do_POST(self):
        req = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
        if req['model'] == 'critic-model':
            reviews.append(req)
            msg = assistant(next(review_replies))
        else:
            primary.append(req)
            msg = next(primary_replies)
        self.reply({'choices': [{'index': 0, 'message': msg,
                                 'finish_reason': 'tool_calls' if 'tool_calls' in msg else 'stop'}]})


with ThreadingHTTPServer(('127.0.0.1', 0), Fixture) as server, tempfile.TemporaryDirectory(prefix='hach-wire-') as folder:
    thread = Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        top = Path(folder)
        work = top / 'work'
        work.mkdir()
        home = top / 'home'
        home.mkdir(mode=0o700)
        (work / 'evidence.txt').write_text('FILE-OBSERVATION\n')
        endpoint = f'http://127.0.0.1:{server.server_port}/v1'
        env = {'PATH': os.environ['PATH'], 'HOME': str(home), 'GHCRTS': '-N2'}
        args = [sys.argv[1], '--print', '--extended', '--provider', 'openai-compatible',
                '--base-url', endpoint, '--model', 'primary-model', '--critic-provider',
                'openai-compatible', '--critic-base-url', endpoint, '--critic-model', 'critic-model',
                '--permission-mode', 'plan']
        for flags, expected in [(['Review my work.'], 'Review complete.'),
                                (['--continue', 'Continue.'], 'Resumed.')]:
            result = subprocess.run(args + flags, cwd=work, env=env, capture_output=True, text=True, timeout=30)
            assert result.returncode == 0 and expected in result.stdout, result
    finally:
        server.shutdown()
        thread.join()

assert len(reviews) == 2 and len(primary) == 4, (reviews, primary)
one, two = [next(m['content'] for m in req['messages'] if m['role'] == 'user') for req in reviews]
assert '<focus>\nFIRST-SCOPE\n</focus>' in one and '<focus>\nSECOND-SCOPE\n</focus>' in two
markers = ['[tool call critic({"focus":"FIRST-SCOPE"})]', 'FIRST-REVIEW-RESULT',
           'CURRENT-CLAIM', '[tool call read_file(', 'FILE-OBSERVATION']
positions = [two.index(marker) for marker in markers]
assert positions == sorted(positions), positions
for req in primary[-2:]:
    messages = req['messages']
    assert any(c['id'] == 'active-second' for m in messages for c in m.get('tool_calls') or [])
    assert any(m.get('tool_call_id') == 'active-second' and 'SECOND-REVIEW-RESULT' in m['content'] for m in messages)
assert reviews[0]['messages'][0] == reviews[1]['messages'][0]
assert 'rigorous devil\'s advocate' in reviews[0]['messages'][0]['content']
print('PASS prior review, assistant claim, sibling result and focus retained')
print('PASS primary call and result retained on the next turn and after --continue')
active = ['[tool call critic({"focus":"FIRST-SCOPE"})]' in one,
          '[tool call critic({"focus":"SECOND-SCOPE"})]' in two]
if any(active):
    print(f'FAIL Critic received its own in-flight call: {active}')
    sys.exit(1)
assert 'Assistant:' not in one
print('PASS Critic did not receive either in-flight call')
