import json
import os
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
                                    'test-background-output.py', 'test-hook-warning.py', 'test-push-notification.py',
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

    def test_startup_and_fetch_fixtures_run_on_both_platforms(self):
        for fixture in ('test-tui-startup.py', 'test-web-fetch.py'):
            with self.subTest(fixture=fixture):
                p = plan(['scripts/' + fixture])
                self.assertEqual(p['cli'], [fixture])
                self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])

    def test_full_fallback(self):
        for paths in (None, ['odd path\nwith whitespace'], ['cabal.project.freeze'],
                      ['.github/workflows/ci.yml'], ['scripts/ci_hspec.py']):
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
                    env={k: v for k, v in os.environ.items() if k != 'GITHUB_OUTPUT'}))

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


if __name__ == '__main__':
    unittest.main()
