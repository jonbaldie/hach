#!/usr/bin/env python3
"""Replay the Hach v0.1.48 TUI cumulative usage issue on an isolated loopback provider."""

import contextlib


import fcntl


import json


import os


import pathlib


import pty


import select


import shutil


import signal


import struct


import subprocess


import sys


import tempfile


import termios


import threading


import time


import traceback


from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


EVIDENCE = pathlib.Path(__file__).resolve().parent


HACH = shutil.which('hach')


assert HACH


RUN_ID = time.strftime('%H%M%S')


OUT = EVIDENCE / RUN_ID


OUT.mkdir(exist_ok=False)


def log(event):
    line = json.dumps(event, ensure_ascii=False)
    with (OUT / 'events.jsonl').open('a') as f:
        f.write(line + '\n')


def save(path, value):
    (OUT / path).write_text(json.dumps(value, indent=2, ensure_ascii=False) + '\n')


def tool(name, cid, arguments):
    return {'role': 'assistant', 'content': None, 'tool_calls': [
        {'id': cid, 'type': 'function', 'function': {'name': name, 'arguments': json.dumps(arguments)}}
    ]}


def answer(content):
    return {'role': 'assistant', 'content': content}


def reply(message, cost=0.015, status=200, gate=None):
    return (message, cost, status, gate)


class Fixture:
    def __init__(self, name):
        self.name = name
        self.requests = []
        self.responses = []
        self.gets = []
        self.release = threading.Event()
        owner = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *_):
                pass
            def respond(self, status, obj):
                data = json.dumps(obj).encode()
                try:
                    self.send_response(status)
                    self.send_header('Content-Type', 'application/json')
                    self.send_header('Content-Length', str(len(data)))
                    self.end_headers()
                    self.wfile.write(data)
                except (BrokenPipeError, ConnectionResetError):
                    pass
            def do_GET(self):
                owner.gets.append(self.path)
                models = [{'id': m, 'context_length': 64000} for m in ('main-model', 'review-model', 'settings-model', 'env-model')]
                self.respond(200, {'data': models})
            def do_POST(self):
                request = json.loads(self.rfile.read(int(self.headers['Content-Length'])))
                i = len(owner.requests)
                owner.requests.append(request)
                log({'fixture': name, 'post': i, 'model': request.get('model'),
                     'tools': [t['function']['name'] for t in request.get('tools', [])]})
                if i >= len(owner.responses):
                    self.respond(400, {'error': {'message': 'Unexpected request to fixture'}})
                    return
                msg, cost, status, gate = owner.responses[i]
                if gate is not None:
                    gate.set()
                    owner.release.wait(25)
                usage = dict(prompt_tokens=20, completion_tokens=5, total_tokens=25, cost=cost)
                body = {'usage': usage}
                if status >= 400:
                    body['error'] = {'message': msg}
                else:
                    body['choices'] = [{'message': msg, 'finish_reason': 'tool_calls' if 'tool_calls' in msg else 'stop'}]
                self.respond(status, body)

        self.server = ThreadingHTTPServer(('127.0.0.1', 0), Handler)
        self.thread = threading.Thread(target=self.server.serve_forever, name=name)
        self.thread.start()
        self.url = f'http://127.0.0.1:{self.server.server_port}/v1'
        log({'start_fixture': self.name, 'port': self.server.server_port, 'cleanup': 'shutdown, server_close, join'})
    def close(self):
        self.release.set()
        self.server.shutdown()
        self.server.server_close()
        self.thread.join(timeout=3)
        assert not self.thread.is_alive()
        save(self.name + '-requests.json', self.requests)
        save(self.name + '-gets.json', self.gets)
        log({'closed_fixture': self.name, 'port': self.server.server_port})
    def add(self, *responses):
        self.responses.extend(responses)
    def wait(self, n, timeout=12):
        end = time.monotonic() + timeout
        while len(self.requests) < n:
            assert time.monotonic() < end, (self.name, n, len(self.requests))
            time.sleep(.03)


@contextlib.contextmanager
def environment(name):
    with tempfile.TemporaryDirectory(prefix='hach-explore-') as directory:
        root = pathlib.Path(directory)
        home, workspace = root / 'home', root / 'workspace'
        home.mkdir(mode=0o700)
        workspace.mkdir()
        env = dict(PATH=os.environ['PATH'], HOME=str(home), XDG_CONFIG_HOME=str(home / '.config'),
                   CLAUDE_CONFIG_DIR=str(home), LC_ALL='C.UTF-8', TERM='xterm-256color',
                   GHCRTS='-N2', PYTHONDONTWRITEBYTECODE='1')
        log({'isolation': name, 'state': 'fresh HOME and workspace', 'credentials': 'none',
             'cwd': str(workspace), 'cleanup': 'TemporaryDirectory'})
        with contextlib.ExitStack() as stack:
            def fixture(suffix):
                instance = Fixture(name + '-' + suffix)
                stack.callback(instance.close)
                return instance
            yield home, workspace, env, fixture
        log({'closed_isolation': name})


def command(primary, *args):
    return [HACH, '--provider', 'openai-compatible', '--base-url', primary.url, '--model',
            'main-model', '--extended', '--effort', 'medium', '--permission-mode', 'acceptEdits',
            '--max-turns', '12', *args]


def meta(home):
    files = list((home / '.hach/sessions').glob('*/*.meta.json'))
    return [json.loads(p.read_text()) for p in files]


def check(label, condition, detail=''):
    print(('PASS ' if condition else 'OBSERVED ') + label + (': '+str(detail) if detail else ''), flush=True)
    log({'check': label, 'passed': bool(condition), 'detail': detail})


class Terminal:
    def __init__(self, name, workspace, env, primary, args):
        self.name=name
        self.master, slave = pty.openpty()
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack('HHHH', 42, 140, 0, 0))
        cmd=command(primary,*args)
        self.raw=bytearray()
        log({'tui':name,'command':cmd})
        self.proc=subprocess.Popen(cmd,cwd=workspace,env=env,stdin=slave,stdout=slave,stderr=slave,start_new_session=True)
        os.close(slave)
        log({'started':name, 'pid':self.proc.pid,'cleanup':'/quit or KILL process group; wait; close PTY'})
    def read(self,timeout=.1):
        if select.select([self.master],[],[],timeout)[0]:
            try:
                self.raw.extend(os.read(self.master,65536))
            except OSError:
                pass
    def wait(self,text,start=0,timeout=12):
        end=time.monotonic()+timeout
        while text not in self.raw[start:]:
            assert time.monotonic()<end and self.proc.poll() is None,(self.name,text,self.raw[-1200:])
            self.read()
    def send(self,command):
        start=len(self.raw)
        log({'tui_action':self.name,'keys':repr(command)})
        os.write(self.master,command)
        return start
    def submit(self,command,expected):
        start=self.send(command+b'\r')
        self.wait(expected,start)
    def close(self):
        if self.proc.poll() is None:
            with contextlib.suppress(OSError):
                self.send(b'/quit\r')
            end=time.monotonic()+3
            while time.monotonic()<end and self.proc.poll() is None:
                self.read()
        if self.proc.poll() is None:
            os.killpg(self.proc.pid,signal.SIGKILL)
        self.proc.wait()
        self.read(0)
        os.close(self.master)
        (OUT/(self.name+'.ansi')).write_bytes(self.raw)
        log({'closed':self.name,'pid':self.proc.pid,'exit':self.proc.returncode})


def cost_resume():
    import re
    with environment('cost-resume') as (home, workspace, env, fixture):
        primary=fixture('primary')
        primary.add(reply(tool('critic','first-review',{'focus':'Check the result'}),cost=.01),
                    reply(answer('Review: check the unit.'),cost=.02),
                    reply(answer('FIRST-ANSWER'),cost=.01),
                    reply(answer('SECOND-ANSWER'),cost=.01))
        def capture_cost(term, label):
            start=term.send(b'/cost\r')
            term.wait(b'Session Cumulative:', start)
            end=time.monotonic()+.3
            while time.monotonic()<end:
                term.read()
            t=term.raw[start:].decode(errors='replace')
            t=re.sub(r'\x1b(?:\[[\d;?]*[\x20-\x2f]*[\x40-\x7e]|\(B)','',t)
            t=re.sub(r' +',' ',t)
            i=t.index('Session Cumulative:')
            j=t.index('Reported API Cost:',i) if 'Reported API Cost:' in t[i:] else i
            excerpt=t[i:j+80 if j>i else i+180].strip()
            (OUT / (label+'.txt')).write_text(excerpt+'\n')
            print(label,excerpt,flush=True)
            return excerpt
        initial=Terminal('cost-initial',workspace,env,primary,['Ask the critic to check the unit.'])
        try:
            initial.wait(b'FIRST-ANSWER')
            before=capture_cost(initial,'before-resume')
            check('first run displays all 75 reported tokens and $0.04',
                  '75 tokens' in before and '$0.0400' in before and '25 critic ($0.0200)' in before)
        finally:
            initial.close()
        old=meta(home)
        save('cost-before-meta.json',old)
        check('saved first run reports $0.04',len(old)==1 and abs(old[0]['cost_usd']-.04)<1e-8)
        resumed=Terminal('cost-reopened',workspace,env,primary,['--continue'])
        try:
            resumed.wait(b'Type a task prompt')
            opened=capture_cost(resumed,'on-resume')
            check('resume keeps previously visible session cost and token totals',
                  '75 tokens' in opened and '$0.0400' in opened and '25 critic ($0.0200)' in opened)
            resumed.submit(b'Continue the same session',b'SECOND-ANSWER')
            after=capture_cost(resumed,'after-resume')
            check('resumed cumulative display includes prior review and new request',
                  '100 tokens' in after and '$0.0500' in after and '25 critic ($0.0200)' in after)
        finally:
            resumed.close()
        new=meta(home)
        save('cost-after-meta.json',new)
        check('saved session identity and billed cost still correct',
              len(new)==1 and new[0]['id']==old[0]['id'] and abs(new[0]['cost_usd']-.05)<1e-8)
        check('exactly four requests including one tool-free review',len(primary.requests)==4 and
              not primary.requests[1].get('tools') and bool(primary.requests[3].get('tools')))



if __name__ == '__main__':
    log({'build': HACH, 'version': subprocess.check_output([HACH, '--version'], env=dict(PATH=os.environ['PATH'], GHCRTS='-N2'), text=True).strip()})
    cost_resume()
    print('Evidence:', OUT, flush=True)
