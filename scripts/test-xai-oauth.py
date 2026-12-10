"""Run Hach's public xAI OAuth commands against a credential-free ACP fixture."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


PROBE = 'fixture-credential-must-not-be-printed'
FIXTURE = Path(__file__).resolve().parent / 'xai'


def verify(binary, root):
    home = root / 'home'
    workspace = root / 'workspace'
    home.mkdir(mode=0o700)
    workspace.mkdir()
    log = root / 'rpc.jsonl'
    env = dict(os.environ, HOME=str(home), XDG_CONFIG_HOME=str(home / '.config'),
               PATH=f'{FIXTURE}{os.pathsep}{os.environ["PATH"]}', GHCRTS='-N2',
               HACH_PROVIDER='xai', GROK_HOME=str(root / 'wrong-home'),
               XAI_API_KEY=PROBE, OPENAI_API_KEY=PROBE, CURSOR_API_KEY=PROBE,
               GROK_XAI_API_BASE_URL='https://invalid.example',
               GROK_MODELS_BASE_URL='https://invalid.example',
               GROK_OIDC_ISSUER='https://invalid.example', HTTPS_PROXY='http://127.0.0.1:9')

    def run(*args, mode='success', status=0, updates=None):
        log.write_text('', encoding='utf-8')
        (root / 'fixture-mode').write_text(mode, encoding='utf-8')
        result = subprocess.run([binary, *args], cwd=workspace,
                                env=dict(env, **(updates or {})),
                                text=True, stdin=subprocess.DEVNULL, capture_output=True, timeout=30)
        assert result.returncode == status, (args, mode, result)
        assert PROBE not in result.stdout + result.stderr, (args, mode, 'credential in Hach output')
        entries = [json.loads(line) for line in log.read_text(encoding='utf-8').splitlines()]
        assert not (root / 'wrong-home').exists(), 'inherited GROK_HOME was used'
        if entries:
            assert entries[0]['inherited'] == [], entries[0]
            assert Path(entries[0]['parent_home']) == home, entries[0]
            assert Path(entries[0]['home']) == home / '.hach' / 'xai', entries[0]
            assert entries[0]['cwd'] == entries[0]['home'], entries[0]
            for entry in entries[1:]:
                if entry.get('method') == 'session/new':
                    assert Path(entry['params']['cwd']) == workspace, entry
        return result, entries

    def prompt(*args, **kwargs):
        result, entries = run('--print', '--output-format', 'json', *args, **kwargs)
        assert result.stdout, result
        return json.loads(result.stdout), [e['method'] for e in entries if 'method' in e]

    def expect_error(args, text, methods, **kwargs):
        result, observed = prompt(*args, status=1, **kwargs)
        assert text.lower() in result['error'].lower(), (text, result)
        assert observed == methods, observed

    auth = ['initialize', 'authenticate']
    session = auth + ['session/new']
    expect_error(['Hello'], 'hach auth login xai', ['initialize'])
    _, entries = run('auth', 'login', 'xai', mode='login-failed', status=1)
    assert entries[0]['argv'] == ['login', '--oauth'], entries
    expect_error(['Hello'], 'hach auth login xai', ['initialize'])
    result, entries = run('auth', 'login', 'xai')
    assert 'Fixture OAuth completed' in result.stdout, result
    assert entries[0]['argv'] == ['login', '--oauth'], entries
    assert (home / '.hach' / 'xai').stat().st_mode & 0o077 == 0

    expect_error(['Hello'], 'hach auth login xai', ['initialize'], mode='no-cached-method')
    expect_error(['Hello'], 'hach auth login xai', auth, mode='expired')
    expect_error(['Hello'], 'protocol', ['initialize'], mode='wrong-version')
    for mode in ('malformed-auth', 'dropped-auth'):
        result, observed = prompt('Hello', status=1, mode=mode)
        assert result['error'] and observed == auth, (result, observed)
    result, entries = run('auth', 'models', 'xai', mode='expired', status=1)
    assert [e['method'] for e in entries[1:]] == auth, entries
    assert 'hach auth login xai' in result.stderr, result
    result, entries = run('auth', 'models', 'xai', mode='unsupported-close')
    assert result.stdout.splitlines() == ['grok-fixture', 'grok-fixture-two'], result
    assert [e['method'] for e in entries[1:]] == session + ['session/close'], entries

    for flag in [['--base-url', 'https://invalid.example'], ['--max-turns', '2'],
                 ['--max-budget-usd', '2'], ['--autocompact', '50k'], ['--slimline'],
                 ['--append-system-prompt', 'override'], ['--add-dir', '/tmp'],
                 ['--permission-mode', 'plan']]:
        expect_error([*flag, 'Hello'], 'not supported' if flag[0] == '--permission-mode' else flag[0], [])
    for effort_flag in (['--effort', 'auto'], ['--effort=high']):
        expect_error([*effort_flag, 'Hello'], '--effort is not supported', [])
    expect_error(['/goal complete the fixture'], '/goal', [])
    settings = workspace / '.hach' / 'settings.json'
    settings.parent.mkdir()
    for config, expected in [({'permission_rules': [{'action': 'deny', 'tool': 'bash'}]}, 'permission_rules'),
                             ({'effort_level': 'high'}, 'effort_level')]:
        settings.write_text(json.dumps(config), encoding='utf-8')
        expect_error(['Hello'], expected, [])
    settings.unlink()

    expect_error(['--model', 'not-on-the-plan', 'Hello'], 'model', session)
    expect_error(['Hello'], 'quota', session + ['session/prompt', 'session/close'], mode='quota')
    result, observed = prompt('Hello', status=1, mode='drop-prompt')
    assert result['error'] and observed == session + ['session/prompt'], (result, observed)
    result, observed = prompt('--provider', 'xai', 'Hello')
    assert result == {'answer': 'Grok ACP fixture replied'}, result
    assert observed == session + ['session/prompt', 'session/close'], observed
    for args in (['Hello'], ['--model', 'grok-fixture-two', 'Hello']):
        expect_error(args, 'model', session + ['session/set_model'], mode='reject-model')
    result, observed = prompt('Hello', mode='reordered')
    assert result == {'answer': 'Grok ACP fixture replied'}, result
    assert observed == session + ['session/set_model', 'session/prompt', 'session/close'], observed
    result, observed = prompt('--model', 'grok-fixture-two', 'Hello', mode='null-auth-metadata')
    assert result == {'answer': 'Grok ACP fixture replied'}, result
    assert observed == session + ['session/set_model', 'session/prompt', 'session/close'], observed
    result, entries = run('--print', '--output-format', 'json', 'check permission')
    assert json.loads(result.stdout) == {'answer': 'Fixture tool declined'}, result
    assert [e['permission'] for e in entries if 'permission' in e] == [
        {'outcome': 'selected', 'optionId': 'no'},
    ], entries
    expect_error(['--continue', '--provider', 'openai-compatible', 'Hello'], 'resum', [])
    expect_error(['--continue', 'Hello'], 'resum', [])

    project_config = workspace / '.grok'
    project_config.mkdir()
    expect_error(['Hello'], 'configuration', [])
    project_config.rmdir()
    for path in (workspace / '.envrc', workspace / '.mcp.json',
                 home / '.hach' / 'xai' / 'config.toml'):
        path.touch()
        expect_error(['Hello'], 'configuration', [])
        path.unlink()
    xai_home = home / '.hach' / 'xai'
    xai_home.chmod(0o755)
    expect_error(['Hello'], 'private HOME', [])
    _, entries = run('auth', 'login', 'xai', status=1)
    assert not entries, entries
    xai_home.chmod(0o700)

    expect_error(['Hello'], 'grok', [], updates={'PATH': os.defpath})

    result, entries = run('auth', 'logout', 'xai')
    assert 'Signed out of Grok Build.' in result.stdout, result
    assert [entry['argv'] for entry in entries] == [['logout']], entries
    expect_error(['Hello'], 'hach auth login xai', ['initialize'])
    run('auth', 'logout', 'xai')


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(prefix='hach-xai-') as tmp:
        verify(str(Path(sys.argv[1]).resolve()), Path(tmp).resolve())
    print('PASS: xAI OAuth CLI, ACP stream, credential isolation, provider lock, and sign-out')
