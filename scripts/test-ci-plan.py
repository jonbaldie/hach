import json
import os
import shutil
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

from ci_plan import CLI, plan

ROOT = Path(__file__).resolve().parents[1]


class Impact(unittest.TestCase):
    def test_docs_need_no_runner(self):
        p = plan(['README.md', 'docs/agents/domain.md'])
        self.assertFalse(any(p.values()))

    def test_shared_fixture_and_release_workflow(self):
        p = plan(['scripts/test-autocompact.py', '.github/workflows/release.yml'])
        self.assertEqual(p['cli'], ['test-approval-tui.py', 'test-autocompact-tui.py', 'test-autocompact.py',
                                    'test-background-output.py', 'test-foreground-output.py',
                                    'test-hook-warning.py', 'test-push-notification.py',
                                    'test-skill-command.py', 'test-tool-profiles.py', 'test-tui-paste.py',
                                    'test-web-fetch.py'])
        self.assertEqual(p['scripts'], ['test-release-homebrew.py', 'test-release-version.py'])
        self.assertFalse(p['build'] or p['specs'])

    def test_profile_golden_triggers_its_public_gate(self):
        p = plan(['scripts/fixtures/tool-profiles.json'])
        self.assertEqual(p['cli'], ['test-tool-profiles.py'])
        self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])

    def test_docker_fixture_needs_linux_only(self):
        p = plan(['scripts/chatgpt-plan/journey.py'])
        self.assertEqual(p['cli'], ['test-chatgpt-plan.sh'])
        self.assertEqual(p['runners'], ['ubuntu-latest'])

    def test_integration_executable_build_does_not_run_unrelated_tests(self):
        p = plan(['test-integration/IntegrationSpec.hs'])
        self.assertTrue(p['build'])
        self.assertFalse(p['runners'] or p['scripts'])

    def test_ui_change_triggers_wide_glyph_check(self):
        p = plan(['src/Hach/TUI/UI.hs'])
        self.assertIn('check-wide-glyphs.py', p['scripts'])

    def test_src_change_triggers_sync_exceptions_check(self):
        p = plan(['src/Hach/Skills.hs'])
        self.assertIn('check-sync-exceptions.py', p['scripts'])

    def test_dev_launcher_runs_on_both_platforms(self):
        p = plan(['scripts/hach-dev'])
        self.assertEqual(p['cli'], ['test-hach-dev.py'])
        self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])

    def test_repro_299_runs_on_both_platforms(self):
        p = plan(['scripts/repro-299.py'])
        self.assertEqual(p['cli'], ['repro-299.py'])
        self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])
        self.assertFalse(p['full'] or p['build'] or p['specs'])

    def test_new_public_fixtures_run_on_both_platforms(self):
        for fixture in ('test-tui-startup.py', 'test-web-fetch.py', 'test-foreground-output.py'):
            with self.subTest(fixture=fixture):
                p = plan(['scripts/' + fixture])
                self.assertEqual(p['cli'], [fixture])
                self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])

    def test_full_fallback(self):
        for paths in (None, ['odd path\nwith whitespace'], ['cabal.project.freeze'],
                      ['.github/workflows/ci.yml'], ['scripts/ci_hspec.py'],
                      ['scripts/ci_plan.py'], ['scripts/ci_version.py'],
                      ['scripts/verified_pr_run.py'], ['scripts/verified-pr-run.sh']):
            with self.subTest(paths=paths):
                p = plan(paths)
                self.assertTrue(p['full'])
                self.assertEqual(p['specs'], ['*'])
                self.assertEqual(set(p['cli']), set(CLI))
                self.assertEqual(len(p['runners']), 2)

    def test_real_merge_delta_includes_both_sides_of_rename(self):
        with tempfile.TemporaryDirectory() as tmp:
            def git(*args):
                subprocess.run(['git', *args], cwd=tmp, check=True, capture_output=True)

            def select(base):
                return json.loads(subprocess.check_output(
                    [sys.executable, str(ROOT / 'scripts/ci_plan.py'), '--base', base], cwd=tmp,
                    env={k: v for k, v in os.environ.items() if not k.startswith('GITHUB_')}))

            git('init', '-b', 'main')
            git('config', 'user.name', 'CI')
            git('config', 'user.email', 'ci@example.invalid')
            script = Path(tmp, 'scripts/repro-191.py')
            script.parent.mkdir()
            script.touch()
            git('add', '.')
            git('commit', '-m', 'base')
            git('switch', '-c', 'pr')
            git('mv', 'scripts/repro-191.py', 'README.md')
            git('commit', '-m', 'move')
            git('switch', 'main')
            git('merge', '--no-ff', 'pr', '-m', 'merge')
            self.assertEqual(select('HEAD^1')['cli'], ['repro-191.py'])
            self.assertTrue(select('missing-ref')['full'])


class VersionPlan(unittest.TestCase):
    base_cabal = b"name: hach\nversion:  0.1.40.0\nsynopsis: Hach\n"
    bumped = base_cabal.replace(b"0.1.40", b"0.1.41")
    repo = 'owner/hach'

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.package = self.root / 'hach.cabal'
        self.event = self.root / '.git/event.json'
        self.git('init', '-b', 'main')
        self.git('config', 'user.name', 'CI')
        self.git('config', 'user.email', 'ci@example.invalid')
        self.git('config', 'core.autocrlf', 'false')
        (self.root / 'scripts').mkdir()
        self.gh = self.root / '.git/gh'
        self.gh.write_text("""#!/bin/sh
[ "$1" = api ] && [ "$#" = 2 ] || exit 1
jq -ec --arg route "$2" '.[$route] // error("unavailable")' .git/api.json
""")
        self.gh.chmod(0o755)
        self.env = {k: v for k, v in os.environ.items()
                    if not k.startswith(('GITHUB_', 'HACH_VERSION_ONLY'))}

    def git(self, *args):
        return subprocess.check_output(['git', *args], cwd=self.root, stderr=subprocess.PIPE,
                                       text=True).strip()

    def merge(self, before=None, after=None, extra=None, candidate_mode=None, symlink=False,
              base_symlink=False):
        if base_symlink:
            self.package.symlink_to(self.base_cabal.decode())
        else:
            self.package.write_bytes(self.base_cabal if before is None else before)
        self.git('add', '.')
        self.git('commit', '--allow-empty', '-m', 'base')
        self.git('switch', '-c', 'pr')
        if base_symlink:
            self.package.unlink()
        self.package.write_bytes(self.bumped if after is None else after)
        if extra:
            path = self.root / extra
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b'changed')
        if symlink:
            self.package.unlink()
            self.package.symlink_to(self.bumped.decode())
        if candidate_mode:
            self.package.chmod(candidate_mode)
        self.git('add', '.')
        self.git('commit', '--allow-empty', '-m', 'candidate')
        self.git('switch', 'main')
        self.git('merge', '--no-ff', 'pr', '-m', 'test merge')
        self.payload = {'pull_request': {
            side: {'repo': {'full_name': self.repo, 'id': 15}, 'sha': self.git('rev-parse', parent), 'ref': branch}
            for side, parent, branch in [('base', 'HEAD^1', 'main'), ('head', 'HEAD^2', 'pr')]}}
        self.event.write_text(json.dumps(self.payload))
        api = (ROOT / 'scripts/fixtures/full-base-api.json').read_text()
        (self.root / '.git/api.json').write_text(api.replace('TREE', self.git('rev-parse', 'HEAD^1^{tree}'))
                                                 .replace('COMMIT', self.git('rev-parse', 'HEAD^1')))
        self.env.update(GITHUB_EVENT_NAME='pull_request', GITHUB_REPOSITORY=self.repo,
                        GITHUB_REPOSITORY_ID='15', PATH=str(self.gh.parent) + ':' + os.environ['PATH'],
                        GITHUB_SHA=self.git('rev-parse', 'HEAD'), GITHUB_EVENT_PATH=str(self.event))

    def command(self, *args, **env):
        return subprocess.run([sys.executable, str(ROOT / 'scripts/ci_plan.py'), *args],
                              cwd=self.root, env={**self.env, **env},
                              capture_output=True, text=True)

    def select(self, *args, **env):
        proc = self.command(*(args or ('--base', 'HEAD^1')), **env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return json.loads(proc.stdout)

    def test_qualified_candidate_and_shadow_golden(self):
        self.merge()
        focused = self.select(HACH_VERSION_ONLY='true')
        golden = json.loads((ROOT / 'scripts/fixtures/version-only-plan.json').read_text())
        golden['tree'] = self.git('rev-parse', 'HEAD^{tree}')
        golden['evidence']['base_tree'] = self.git('rev-parse', 'HEAD^1^{tree}')
        self.assertEqual(focused, golden)
        shadow = self.select()
        self.assertEqual(shadow['scope'], 'full')
        self.assertTrue(shadow['would_qualify'])
        self.assertEqual(shadow['evidence'], golden['evidence'])
        self.assertEqual(shadow['specs'], ['*'])
        self.assertTrue(shadow['full'] and shadow['haskell'] and shadow['build'])
        self.assertEqual(set(shadow['cli']), set(CLI))
        self.assertEqual(shadow['runners'], golden['runners'])

    def assert_full(self, **env):
        p = self.select(HACH_VERSION_ONLY='true', **env)
        self.assertEqual((p['scope'], p['full'], p['would_qualify'], p['specs']),
                         ('full', True, False, ['*']), p)
        self.assertEqual(set(p['cli']), set(CLI))
        return p

    def test_changed_bytes_outside_patch_and_ambiguous_versions(self):
        for label, before, after in [
            ('dependency', self.base_cabal, self.bumped + b'build-depends: extra\n'),
            ('whitespace', self.base_cabal, self.bumped.replace(b'  0', b' 0')),
            ('crlf', self.base_cabal, self.bumped.replace(b'\n', b'\r\n')),
            ('no final newline', self.base_cabal, self.bumped.rstrip()),
            ('duplicate', self.base_cabal + b'VERSION: junk\n', self.bumped + b'VERSION: junk\n'),
            ('indented', self.base_cabal.replace(b'version', b' version'),
             self.bumped.replace(b'version', b' version')),
            ('non-ASCII edit', self.base_cabal + b'-- \xff', self.bumped + b'-- \xfe'),
            *[(v.decode(), self.base_cabal, self.bumped.replace(b'0.1.41.0', v)) for v in
              (b'0.1.9.0', b'0.1.42.0', b'0.2.41.0', b'1.1.41.0', b'0.1.41.1', b'0.1.041.0', b'0.1.41-rc1')],
        ]:
            with self.subTest(label=label):
                self.merge(before, after)
                self.assert_full()
                self.git('reset', '--hard', 'HEAD^1')
                self.git('branch', '-D', 'pr')

    def test_other_paths_and_file_modes(self):
        for change in ({'extra': 'README.md'}, {'extra': 'src/Hach.hs'},
                       {'extra': '.github/workflows/ci.yml'}, {'extra': 'test/Spec.hs'},
                       {'candidate_mode': 0o755}, {'symlink': True}):
            with self.subTest(change=change):
                self.merge(**change)
                self.assert_full()
                self.git('reset', '--hard', 'HEAD^1')
                self.git('branch', '-D', 'pr')

    def test_version_strings_in_unchanged_symlink_mode_are_not_package_blobs(self):
        self.merge(base_symlink=True, symlink=True)
        self.assert_full()

    def test_rollout_requires_exact_trusted_merge_context(self):
        self.merge()
        for override in ({'GITHUB_SHA': self.git('rev-parse', 'HEAD^2')},
                         {'GITHUB_EVENT_NAME': 'pull_request_target'},
                         {'GITHUB_REPOSITORY': 'fork/hach'}, {'GITHUB_EVENT_PATH': '/missing'}):
            with self.subTest(override=override):
                self.assert_full(**override)
        for side, field, value in [('head', 'repo', {'full_name': 'fork/hach'}),
                                   ('base', 'repo', {'full_name': 'another/hach', 'id': 15}),
                                   ('head', 'repo', {'full_name': self.repo, 'id': 16}),
                                   ('base', 'ref', 'not-main'),
                                   ('base', 'sha', '0' * 40), ('head', 'sha', '0' * 40)]:
            with self.subTest(side=side, field=field):
                original = self.payload['pull_request'][side][field]
                self.payload['pull_request'][side][field] = value
                self.event.write_text(json.dumps(self.payload))
                self.assert_full()
                self.payload['pull_request'][side][field] = original
        for raw in ('{}', 'null', '{'):
            self.event.write_text(raw)
            self.assert_full()

    def test_requires_successful_unambiguous_base_proof(self):
        self.merge()
        for proof in ('exit 0', 'echo false', 'echo 972; exit 1', 'echo -1', 'echo "972 973"'):
            with self.subTest(proof=proof):
                self.gh.write_text('#!/bin/sh\n' + proof + '\n')
                p = self.assert_full()
                self.assertIsNone(p['evidence']['full_run'])
                self.assertEqual(p['evidence']['base_tree'], self.git('rev-parse', 'HEAD^1^{tree}'))

    def test_three_component_decimal_patch_and_uncommitted_file(self):
        self.merge(self.base_cabal.replace(b'0.1.40.0', b'0.1.9'),
                   self.base_cabal.replace(b'0.1.40.0', b'0.1.10'))
        self.package.write_bytes(b'uncommitted bytes')
        p = self.select(HACH_VERSION_ONLY='true')
        self.assertEqual(p['scope'], 'version-only')
        self.assertEqual(p['evidence']['new_version'], '0.1.10')
        self.assertFalse(self.select('--base', 'HEAD^2', HACH_VERSION_ONLY='true')['would_qualify'])

    def test_shadow_eligibility_does_not_add_a_tag_gate(self):
        self.merge()
        plan = self.select()
        self.assertTrue(plan['would_qualify'])
        plan['scripts'] = []
        result = self.command('--run', 'scripts', CI_PLAN=json.dumps(plan))
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_runner_rejects_plan_for_another_checkout(self):
        self.merge()
        p = self.select()
        p['scripts'] = []
        p['tree'] = self.git('rev-parse', 'HEAD^1^{tree}')
        for platform in ('scripts', 'Linux', 'macOS'):
            with self.subTest(platform=platform):
                proc = self.command('--run', platform, CI_PLAN=json.dumps(p))
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn('tree', proc.stderr)

    def test_full_runner_clears_inherited_hspec_subset(self):
        self.merge()
        p = self.select()
        p['cli'] = []
        cabal = self.root / 'cabal'
        cabal.write_text('#!/bin/sh\necho "specs=${HACH_CI_SPECS-ALL}"\n')
        cabal.chmod(0o755)
        proc = self.command('--run', 'Linux', CI_PLAN=json.dumps(p),
                            PATH=str(self.root) + os.pathsep + os.defpath,
                            HACH_CI_SPECS='Hach.FakeSpec')
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), 'specs=ALL')

    def test_patch_preserves_nonzero_fourth_component_in_release_tag(self):
        self.merge(self.base_cabal.replace(b'40.0', b'40.2'), self.bumped.replace(b'41.0', b'41.2'))
        shutil.copy(ROOT / 'scripts/check-release-version.py', self.root / 'scripts')
        p = self.select(HACH_VERSION_ONLY='true')
        self.assertEqual(p['scope'], 'version-only')
        p['scripts'] = []
        proc = self.command('--run', 'scripts', CI_PLAN=json.dumps(p))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('Release tag v0.1.41.2 matches Cabal version 0.1.41.2', proc.stdout)

    def test_scripts_gate_validates_candidate_release_version(self):
        self.merge()
        shutil.copy(ROOT / 'scripts/check-release-version.py', self.root / 'scripts')
        p = self.select(HACH_VERSION_ONLY='true')
        p['scripts'] = []
        proc = self.command('--run', 'scripts', CI_PLAN=json.dumps(p))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('Release tag v0.1.41 matches Cabal version 0.1.41.0', proc.stdout)


if __name__ == '__main__':
    unittest.main()
