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
        self.assertEqual(p['cli'], ['test-approval-tui.py', 'test-autocompact-tui.py', 'test-autocompact.py'])
        self.assertEqual(p['scripts'], ['test-release-homebrew.py', 'test-release-version.py'])
        self.assertFalse(p['build'] or p['specs'])

    def test_docker_fixture_needs_linux_only(self):
        p = plan(['scripts/chatgpt-plan/journey.py'])
        self.assertEqual(p['cli'], ['test-chatgpt-plan.sh'])
        self.assertEqual(p['runners'], ['ubuntu-latest'])

    def test_test_edit_does_not_run_cli_suite(self):
        p = plan(['test/Hach/EnvSpec.hs'])
        self.assertEqual(p['specs'], ['Hach.EnvSpec'])
        self.assertFalse(p['cli'] or p['build'])

    def test_production_edit_reaches_executable_and_specs(self):
        p = plan(['src/Hach/Env.hs'])
        self.assertEqual(set(p['cli']), set(CLI))
        self.assertIn('Hach.EnvSpec', p['specs'])
        self.assertTrue(p['build'])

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
