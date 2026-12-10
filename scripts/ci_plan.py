"""Select Hach CI gates from the delta in GitHub's tested merge tree."""
from __future__ import annotations
import argparse
import json
import os
from pathlib import Path
import subprocess
from typing import Literal, TypedDict

from ci_hspec import haskell_impact
from ci_version import Evidence, git, version_delta
from verified_pr_run import lookup, same_repo

# Each acceptance test consumes the executable in addition to the files listed here.
CLI = {
    'test-hach-dev.py': ('scripts/hach-dev',),
    'test-session-reads.py': (),
    'test-startup-cwd.py': (),
    'test-tui-startup.py': (),
    'test-web-fetch.py': ('scripts/test-autocompact.py',),
    'test-background-output.py': ('scripts/test-autocompact.py',),
    'test-foreground-output.py': ('scripts/test-autocompact.py',),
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
    'test-opencode-go.py': ('scripts/fixtures/opencode-go.json',),
    'test-xai-quota-tui.py': ('scripts/xai/',),
    'test-update.py': (),
    'test-version-surfaces.py': ('scripts/xai/',),
}
LINUX_ONLY = {'repro-tui-scroll.py', 'test-approval-tui.py', 'test-chatgpt-plan.sh'}
SCRIPTS = {
    'test-release-homebrew.py': ('.github/workflows/release.yml',),
    'test-release-version.py': ('.github/workflows/release.yml', 'scripts/check-release-version.py'),
    'test-publish-release.py': ('scripts/publish-release.sh',),
    'test-ci-reuse.py': (),
    'test-ci-hspec.py': (),
    'test-ci-plan.py': ('scripts/fixtures/version-only-plan.json', 'scripts/fixtures/full-base-api.json'),
    'test-ci-workflow.py': (),
    'check-wide-glyphs.py': ('src/Hach/TUI/UI.hs',),
    'check-sync-exceptions.py': ('src/', 'app/'),
}


Scope = Literal['full', 'impact', 'version-only']


class Gates(TypedDict):
    full: bool
    build: bool
    haskell: bool
    specs: list[str]
    cli: list[str]
    scripts: list[str]
    runners: list[str]


class Plan(Gates):
    scope: Scope
    reuse: str | None
    tree: str
    reason: str
    evidence: Evidence | None
    would_qualify: bool


def consumes(path, test, inputs):
    return path == 'scripts/' + test or any(
        path.startswith(i) if i.endswith('/') else path == i for i in inputs)


def plan(paths: list[str] | None = None) -> Gates:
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
    return Gates(full=full, build=full or build, haskell=full or build or bool(hs),
                 specs=specs, cli=sorted(cli), scripts=sorted(scripts), runners=runners)


def trusted_merge() -> bool:
    try:
        env = os.environ
        if env.get('GITHUB_EVENT_NAME') != 'pull_request':
            return False
        pull = json.loads(Path(env['GITHUB_EVENT_PATH']).read_bytes())['pull_request']
        return (pull['base']['ref'] == 'main'
                and git('rev-parse', 'HEAD').decode().strip() == env['GITHUB_SHA']
                and all(same_repo(pull[side]['repo']) and
                        pull[side]['sha'] == git('rev-parse', ref).decode().strip()
                        for side, ref in [('base', 'HEAD^1'), ('head', 'HEAD^2')]))
    except (KeyError, TypeError, OSError, ValueError, subprocess.CalledProcessError):
        return False


def version_scope(base: str) -> tuple[Scope, str, Evidence | None]:
    delta = version_delta(base, 'HEAD')
    if delta is None:
        return 'full', 'Changes exceed a single advancing patch', None
    if not trusted_merge():
        return 'full', 'Cannot verify same-repository PR merge parents', None

    receipt = lookup(full_base=True)
    evidence = Evidence(**delta, base_tree=git('rev-parse', base + '^{tree}').decode().strip(),
                        full_run=receipt['run'] if receipt else None)
    if receipt is None:
        return 'full', 'No verified full run for first parent tree', evidence
    if os.environ.get('HACH_VERSION_ONLY') != 'true':
        return 'full', 'Shadow mode selected full CI for a qualifying patch', evidence
    return 'version-only', 'Exact patch bump and verified full base', evidence


def select(base: str | None) -> Plan:
    tree = git('rev-parse', 'HEAD^{tree}').decode().strip()
    if base is None and os.environ.get('GITHUB_EVENT_NAME') == 'push':
        receipt = lookup()
        if receipt:
            return Plan(**plan([]), tree=tree, scope=receipt['scope'], reuse=receipt['run'],
                        reason='Identical tree passed PR CI', evidence=receipt['evidence'],
                        would_qualify=receipt['scope'] == 'version-only')

    paths = None
    if base == 'HEAD^1':
        try:
            diff = git('diff', '--name-only', '--no-renames', '--ignore-submodules=none',
                       '-z', base, 'HEAD', '--')
            paths = [os.fsdecode(path) for path in diff.split(b'\0') if path]
        except subprocess.CalledProcessError:
            pass
    evidence = None
    if paths is not None and 'hach.cabal' in paths:
        scope, reason, evidence = version_scope(base)
        if scope == 'version-only':
            gates = Gates(
                full=False, haskell=False, build=False, specs=[],
                cli=['repro-305.py', 'test-update.py', 'test-version-surfaces.py'],
                scripts=['test-ci-plan.py', 'test-ci-reuse.py', 'test-ci-workflow.py',
                         'test-publish-release.py', 'test-release-homebrew.py', 'test-release-version.py'],
                runners=['ubuntu-latest', 'macos-15'],
            )
        else:
            gates = plan()
    else:
        gates = plan(paths)
        scope = 'full' if gates['full'] else 'impact'
        reason = 'Full CI required' if gates['full'] else 'Selected by changed paths'
    return Plan(**gates, scope=scope, tree=tree, reuse=None, reason=reason, evidence=evidence,
                would_qualify=bool(evidence and evidence['full_run']))


def run_tests(p, platform):
    if p.get('tree') != git('rev-parse', 'HEAD^{tree}').decode().strip():
        raise SystemExit('CI plan tree differs from checked-out tree')
    if platform == 'scripts':
        if p['scope'] == 'version-only':
            version = p['evidence']['new_version'].split('.')
            tag = 'v' + '.'.join(version[:3] if version[3:] == ['0'] else version)
            subprocess.run(['python3', 'scripts/check-release-version.py', tag], check=True)
        for test in p['scripts']:
            subprocess.run(['python3', 'scripts/' + test], check=True)
        return
    selected = [test for test in p['cli'] if platform == 'Linux' or test not in LINUX_ONLY]
    if p['specs']:
        env = os.environ.copy()
        env.pop('HACH_CI_SPECS', None)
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
        p = select(args.base)
        print(json.dumps(p, indent=2))
        if 'GITHUB_OUTPUT' in os.environ:
            with Path(os.environ['GITHUB_OUTPUT']).open('a') as f:
                print('plan=' + json.dumps(p), file=f)
                if p['reuse']:
                    print('run=' + p['reuse'], file=f)
