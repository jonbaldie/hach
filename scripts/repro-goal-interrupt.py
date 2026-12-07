"""Resume headless Hach after SIGINT at three pending goal inference boundaries."""

import argparse
import json
import os
from pathlib import Path
import re
import signal
import subprocess
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


RECEIPT = "Signed receipt 741-K"
GUIDANCE = "Still need receipt date"
TOOL = "read-receipt"
READ = {"role": "assistant", "content": None, "tool_calls": [{
    "id": TOOL, "type": "function",
    "function": {"name": "bash", "arguments": '{"command":"cat note"}'},
}]}


def without_clock(message):
    if message['role'] != 'user':
        return message
    # Only the generated elapsed-time field can vary between these two runs.
    text = re.sub(r'^(Goal not yet met \(turn [0-9]+ · |Goal achieved \()'
                  r'(?:[0-9]+s|[0-9]+m [0-9]+s|[0-9]+h [0-9]+m)(?= · )',
                  r'\1<elapsed>', message['content'])
    return {**message, 'content': text}


def replay(binary, phase, completed, compact=False):
    waiting = threading.Event()
    release = threading.Event()
    requests = []
    stall_index = len(completed)
    replies = [*completed, 'discarded', 'Done', '{"ok":true,"reason":"receipt checked"}']

    class Endpoint(BaseHTTPRequestHandler):
        def do_POST(self):
            request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            index = len(requests)
            requests.append(request)
            if index >= len(replies):
                self.send_error(400, 'unexpected request')
                return
            if index == stall_index:
                waiting.set()
                release.wait(30)
            reply = replies[index]
            msg = {"role": "assistant", "content": reply} if isinstance(reply, str) else reply
            finish = 'tool_calls' if 'tool_calls' in msg else 'stop'
            body = json.dumps({"choices": [{"message": msg, "finish_reason": finish}],
                               "usage": {"prompt_tokens": 4, "completion_tokens": 2,
                                         "total_tokens": 6, "cost": 0.125}}).encode()
            try:
                self.send_response(200)
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)
            except (BrokenPipeError, ConnectionResetError):
                pass

        def log_message(self, *_):
            pass

    with tempfile.TemporaryDirectory() as home, ThreadingHTTPServer(("127.0.0.1", 0), Endpoint) as server:
        workspace = Path(home) / 'workspace'
        workspace.mkdir()
        Path(workspace, 'note').write_text(RECEIPT)
        listener = threading.Thread(target=server.serve_forever, daemon=True)
        listener.start()
        try:
            env = dict(PATH=os.environ['PATH'], HOME=home, GHCRTS='-N2', LC_ALL='C.UTF-8')
            cmd = [binary, '--print', '--permission-mode', 'dontAsk', '--provider', 'openai-compatible', '--base-url',
                   f'http://127.0.0.1:{server.server_port}/v1', '--model', 'fixture']
            if compact:
                cmd += ['--autocompact', '6']
            opts = dict(cwd=workspace, env=env, encoding='utf-8', stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            with subprocess.Popen(cmd + ['/goal produce a receipt'], **opts) as proc:
                try:
                    if not waiting.wait(15):
                        raise RuntimeError(f'no pending request: {phase}')
                    pending = requests[stall_index]
                    assert bool(pending.get('tools')) == (phase != 'judge')
                    assert RECEIPT in json.dumps(pending['messages'])
                    proc.send_signal(signal.SIGINT)
                    proc.communicate(timeout=8)
                    assert proc.returncode != 0
                finally:
                    release.set()
                    if proc.poll() is None:
                        proc.kill()
            status = subprocess.run(cmd + ['--continue', '/goal'], **opts, timeout=10, check=True)
            assert 'Goal active: produce a receipt' in status.stdout and len(requests) == stall_index + 1
            # The fixture bills only completed calls. Check the same saved session
            # before and after resume, so repeated snapshots cannot hide double billing.
            meta, = (Path(home) / '.hach' / 'sessions').glob('*/*.meta.json')
            assert json.loads(meta.read_bytes())['cost_usd'] == len(completed) * 0.125
            resumed = subprocess.run(cmd + ['--continue', 'confirm the receipt'], **opts, timeout=15, check=True)
            assert 'Goal achieved' in resumed.stderr and len(requests) == len(replies)
            history = requests[-2]['messages']
            if phase == 'judge':
                kept = sum(m.get('role') == 'assistant' and m.get('content') == RECEIPT for m in history) == 1
                print(f'judge saw receipt: yes; restored goal: yes; resumed agent has receipt: {kept}')
                assert kept, 'resuming after interrupt discarded the completed agent answer'
            # The pending agent saw a canonical transcript; the pending judge saw its rendering.
            expected = (requests[0]['messages'][1:] + [{'role': 'assistant', 'content': RECEIPT}]
                        if phase == 'judge' else pending['messages'][1:])
            final_prompt = 'confirm the receipt'
            if phase == 'after not-met':
                # Adjacent guidance and user input share a provider user message.
                assert expected[-1]['role'] == 'user' and GUIDANCE in expected[-1]['content']
                final_prompt = expected[-1]['content'] + '\n\n' + final_prompt
                expected = expected[:-1]
            assert history[1:-1] == expected, (phase, history[1:-1], expected)
            assert history[-1] == {'role': 'user', 'content': final_prompt}
            assert RECEIPT in json.dumps(requests[-1]['messages']) and not requests[-1].get('tools')
            assert json.loads(meta.read_bytes())['cost_usd'] == (len(completed) + 2) * 0.125
            print(f'{phase}: resumed with exact transcript and no duplicated evidence or spend; compaction={compact}')
            if phase == 'after not-met':
                replies.append('verified')
                subprocess.run(cmd + ['--continue', 'next task'], **opts, timeout=15, check=True)
                carried = requests[-1]['messages']
                if not compact:
                    assert {'role': 'user', 'content': final_prompt} in carried, carried
                    assert not any(m.get('content') == '[Earlier reply omitted by Hach]' for m in carried)
                # Ignore the workspace-dependent system prompt. No tool batches or
                # long messages were evicted here: all other wire data must match.
                return [without_clock(msg) for msg in carried[1:]]
        finally:
            release.set()
            server.shutdown()
            listener.join()


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('hach', type=Path)
    binary = parser.parse_args().hach.resolve()
    replay(binary, 'judge', [RECEIPT])
    replay(binary, 'after tool', [READ])
    completed = [RECEIPT, json.dumps({'ok': False, 'reason': GUIDANCE})]
    ordinary = replay(binary, 'after not-met', completed)
    pressured = replay(binary, 'after not-met', completed, compact=True)
    assert ordinary == pressured, ('resumed wire turns changed under pressure', ordinary, pressured)
    print('PASS resumed wire roles and content match except elapsed time, with and without compaction')
