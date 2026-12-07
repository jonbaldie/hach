import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from ci_plan import CLI, plan, run_tests

ROOT = Path(__file__).resolve().parents[1]


class Impact(unittest.TestCase):
    def test_installed_hach_smoke_runs_for_cli_changes_and_on_its_own(self):
        smoke = 'test-installed-hach.sh'
        self.assertIn(smoke, plan(['app/Main.hs'])['cli'])
        selected = plan([f'scripts/{smoke}'])
        self.assertEqual(selected['cli'], [smoke])
        self.assertEqual(selected['runners'], ['ubuntu-latest', 'macos-15'])

    def test_rts_limit_goes_to_public_executable_checks_not_cabal(self):
        with patch.dict(os.environ, GHCRTS='-N16'), patch('ci_plan.subprocess.run') as run, \
                patch('ci_plan.subprocess.check_output', return_value='/build/hach\n') as list_bin:
            run_tests({'specs': ['TUISpec'], 'cli': ['test-installed-hach.sh']}, 'macOS')
        hspec, build, smoke = run.call_args_list
        for call in (hspec, build, list_bin.call_args):
            self.assertNotIn('GHCRTS', call.kwargs['env'])
        self.assertEqual(hspec.kwargs['env']['HACH_CI_SPECS'], 'TUISpec')
        self.assertEqual(smoke.kwargs['env']['GHCRTS'], '-N2')

    def test_docs_need_no_runner(self):
        p = plan(['README.md', 'AGENTS.md', 'CLAUDE.md', 'docs/user-guide.md'])
        self.assertFalse(any(p.values()))

    def test_dev_wrapper_only_runs_its_script_test(self):
        p = plan(['scripts/dev-container.sh'])
        self.assertEqual(p['scripts'], ['test-dev-container.py'])
        self.assertFalse(p['build'] or p['runners'])

    def test_install_gate_changes_select_the_probe_and_its_self_test(self):
        p = plan(['scripts/test-installed-hach.sh'])
        self.assertEqual(p['scripts'], ['test-installed-hach-gate.py'])
        self.assertEqual(p['cli'], ['test-installed-hach.sh'])
        self.assertEqual(p['runners'], ['ubuntu-latest', 'macos-15'])

    def test_shared_fixture_and_release_workflow(self):
        p = plan(['scripts/test-autocompact.py', '.github/workflows/release.yml'])
        self.assertEqual(p['cli'], ['test-approval-tui.py', 'test-autocompact-tui.py', 'test-autocompact.py', 'test-tui-paste.py'])
        self.assertEqual(p['scripts'], ['test-release-homebrew.py', 'test-release-version.py'])
        self.assertFalse(p['build'] or p['specs'])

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
