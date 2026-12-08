"""Select Hach CI gates from the delta in GitHub's tested merge tree."""
import argparse
import json
import os
from pathlib import Path
import subprocess

from ci_hspec import haskell_impact

# Each acceptance test consumes the executable in addition to the files listed here.
CLI = {
    'test-hach-dev.py': ('scripts/hach-dev',),
    'test-session-reads.py': (),
    'test-startup-cwd.py': (),
    'test-tui-startup.py': (),
    'test-web-fetch.py': ('scripts/test-autocompact.py',),
    'test-background-output.py': ('scripts/test-autocompact.py',),
    'test-skill-command.py': ('scripts/test-autocompact.py',),
    'test-tool-profiles.py': ('scripts/test-autocompact.py', 'scripts/fixtures/tool-profiles.json'),
    'test-push-notification.py': ('scripts/test-autocompact.py',),
    'test-hook-warning.py': ('scripts/test-autocompact.py',),
    'test-autocompact.py': (),
    'test-tui-paste.py': ('scripts/test-autocompact.py',),
    'test-autocompact-tui.py': ('scripts/test-autocompact.py',),
    'repro-tui-scroll.py': (),
    'test-inference-retry-tui.py': (),
    'test-approval-tui.py': ('scripts/repro-tui-scroll.py', 'scripts/test-autocompact.py'),
    'test-diff-tui.py': ('scripts/repro-tui-scroll.py',),
    'repro-305.py': (),
    'repro-299.py': (),
    'repro-288.py': (),
    'repro-191.py': (),
    'repro-goal-interrupt.py': (),
    'repro-goal-save-error.py': (),
    'repro-301.py': (),
    'test-chatgpt-plan.sh': ('scripts/chatgpt-plan/',),
    'test-xai-oauth.py': ('scripts/xai/',),
    'test-startup-proxy.py': (),
    'test-model-switch-tui.py': (),
    'test-xai-quota-tui.py': ('scripts/xai/',),
    'test-update.py': (),
}
LINUX_ONLY = {'repro-tui-scroll.py', 'test-approval-tui.py', 'test-chatgpt-plan.sh'}
SCRIPTS = {
    'test-release-homebrew.py': ('.github/workflows/release.yml',),
    'test-release-version.py': ('.github/workflows/release.yml', 'scripts/check-release-version.py'),
    'test-publish-release.py': ('scripts/publish-release.sh',),
    'test-ci-reuse.py': ('scripts/verified-pr-run.sh',),
    'test-ci-hspec.py': (),
    'test-ci-plan.py': (),
    'check-wide-glyphs.py': ('src/Hach/TUI/UI.hs',),
    'check-sync-exceptions.py': ('src/', 'app/'),
}


def consumes(path, test, inputs):
    return path == 'scripts/' + test or any(
        path.startswith(i) if i.endswith('/') else path == i for i in inputs)


def plan(paths=None):
    full = paths is None
    build = False
    hs = []
    cli, scripts = set(), set()
    for path in paths or []:
        if path.startswith(('src/', 'app/', 'test/', 'test-integration/')) and path.endswith('.hs'):
            if not path.startswith('test-integration/'):
                hs.append(path)
            if not path.startswith('test/'):
                build = True
            scripts.update(name for name, inputs in SCRIPTS.items() if consumes(path, name, inputs))
        elif path in {'README.md', 'GLOSSARY.md', 'CODING_STANDARDS.md', 'LICENSE'} or path.startswith('docs/'):
            continue
        else:
            c = {name for name, inputs in CLI.items() if consumes(path, name, inputs)}
            s = {name for name, inputs in SCRIPTS.items() if consumes(path, name, inputs)}
            if not (c or s):
                full = True
            cli.update(c)
            scripts.update(s)
    specs, executable = (['*'], True) if full else haskell_impact(hs)
    if executable:
        cli.update(CLI)
    if full:
        scripts.update(SCRIPTS)
    runners = [os_name for os_name in ('ubuntu-latest', 'macos-15')
               if specs or (cli if os_name == 'ubuntu-latest' else cli - LINUX_ONLY)]
    return dict(full=full, build=full or build, haskell=full or build or bool(hs),
                specs=specs, cli=sorted(cli), scripts=sorted(scripts), runners=runners)


def run_tests(p, platform):
    if platform == 'scripts':
        for test in p['scripts']:
            subprocess.run(['python3', 'scripts/' + test], check=True)
        return
    selected = [test for test in p['cli'] if platform == 'Linux' or test not in LINUX_ONLY]
    if p['specs']:
        env = os.environ.copy()
        if p['specs'] != ['*']:
            env['HACH_CI_SPECS'] = ' '.join(p['specs'])
        subprocess.run(['cabal', 'test', 'hach:test:hach-test', '--test-show-details=always'], env=env, check=True)
    if selected:
        subprocess.run(['cabal', 'build', 'exe:hach'], check=True)
        binary = subprocess.check_output(['cabal', 'list-bin', 'exe:hach'], text=True).strip()
        for test in selected:
            subprocess.run(['bash' if test.endswith('.sh') else 'python3', 'scripts/' + test, binary],
                           check=True, timeout=480 if test == 'test-chatgpt-plan.sh' else None)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--base', help='First parent of the checked-out PR merge commit')
    parser.add_argument('--run', choices=['scripts', 'Linux', 'macOS'])
    args = parser.parse_args()
    if args.run:
        run_tests(json.loads(os.environ['CI_PLAN']), args.run)
    else:
        paths = None
        if args.base:
            diff = subprocess.run(['git', 'diff', '--name-only', '--no-renames', '-z', args.base, 'HEAD', '--'], capture_output=True)
            if diff.returncode == 0:
                paths = [os.fsdecode(p) for p in diff.stdout.split(b'\0') if p]
        p = plan(paths)
        print(json.dumps(p, indent=2))
        if 'GITHUB_OUTPUT' in os.environ:
            with Path(os.environ['GITHUB_OUTPUT']).open('a') as f:
                print('plan=' + json.dumps(p), file=f)
