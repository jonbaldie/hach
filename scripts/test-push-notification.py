#!/usr/bin/env python3
"""Verify that PushNotification reports the text it hands to the desktop command."""
import json
import os
import subprocess
import sys
import tempfile
import threading
from http.server import ThreadingHTTPServer
from importlib import import_module
from pathlib import Path

fixture = import_module('test-autocompact')


def check(binary, root, server):
    macos = sys.platform == 'darwin'
    command = root / ('osascript' if macos else 'notify-send')
    command.write_text('#!/bin/sh\nprintf "%s\\n" "$@" >> "$NOTIFICATION_LOG"\n')
    command.chmod(0o755)
    log = root / 'notifications.txt'
    title, message = 'T' * 99 + '!', 'M' * 199 + '!'
    cases = {
        'at-limit': (title, message, title, message, False),
        'title-long': (title + '?', message, title, message, True),
        'message-long': (title, message + '?', title, message, True),
    }
    calls = [{'id': label, 'type': 'function', 'function': {'name': 'PushNotification',
              'arguments': json.dumps({'title': sent_title, 'message': sent_msg})}}
             for label, (sent_title, sent_msg, *_) in cases.items()]
    server.requests = []
    server.replies = [({'role': 'assistant', 'content': None, 'tool_calls': calls}, None), fixture.answer('DONE')]
    env = dict(PATH=f'{root}{os.pathsep}{os.defpath}', HOME=str(root), XDG_CONFIG_HOME=str(root),
               CLAUDE_CONFIG_DIR=str(root), NOTIFICATION_LOG=str(log), GHCRTS='-N2', LC_ALL='C.UTF-8')
    run = subprocess.run([binary, '--print', '--extended', '--output-format', 'json',
                          '--provider', 'openai-compatible', '--model', 'fixture',
                          '--base-url', f'http://127.0.0.1:{server.server_port}/v1',
                          '--permission-mode', 'dontAsk', '--max-turns', '3', 'Send desktop reminders.'],
                         cwd=root, env=env, text=True, capture_output=True, timeout=15)
    assert run.returncode == 0 and len(server.requests) == 2, (run.returncode, run.stderr[:400])
    results = fixture.matched_tools(server.requests[1]['messages'])
    assert set(results) == set(cases), results.keys()
    args = log.read_text().splitlines()
    for label, (_, _, want_title, want_message, shortened) in cases.items():
        expected = (['-e', f'display notification "{want_message}" with title "{want_title}"']
                    if macos else [want_title, want_message])
        assert args[:2] == expected, f'{label}: desktop command did not receive expected text'
        del args[:2]
        reply = results[label]
        assert reply.startswith('Dispatched notification') and '?' not in reply, f'{label}: inaccurate dispatch result'
        assert f'{want_title} - {want_message}' in reply, f'{label}: missing dispatched text'
        assert ('truncated' in reply.lower()) == shortened, f'{label}: incorrect truncation notice'
        print(f'PASS {label}: dispatch text and truncation notice match desktop command')
    assert not args, 'Unexpected desktop command invocation'


if __name__ == '__main__':
    binary = str(Path(sys.argv[1]).resolve())
    with tempfile.TemporaryDirectory(prefix='hach-notification-') as directory, \
            ThreadingHTTPServer(('127.0.0.1', 0), fixture.Endpoint) as server:
        worker = threading.Thread(target=server.serve_forever, daemon=True)
        worker.start()
        try:
            check(binary, Path(directory), server)
        finally:
            server.shutdown()
            worker.join()
