#!/usr/bin/env python3
"""Run the tap publication step against a disposable Git remote."""
from pathlib import Path
import subprocess
import tempfile
import textwrap
import unittest

ROOT = Path(__file__).resolve().parent.parent


def git(cwd, *args):
    return subprocess.check_output(['git', *args], cwd=cwd, text=True).strip()


class ReleaseHomebrewTest(unittest.TestCase):
    def test_publish_routes_to_the_personal_tap(self):
        workflow = (ROOT / '.github/workflows/release.yml').read_text()
        tap = workflow.split('\n  tap:\n', 1)[1]
        checkout = tap.split('      - uses: actions/checkout@', 1)[1]
        checkout = checkout.split('\n      - ', 1)[0]
        self.assertRegex(checkout, r'(?m)^ +repository: jonbaldie/homebrew-tap *$')

    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = root = Path(temp.name)
        (root / 'dist').mkdir()
        self.manifest = root / 'dist/checksums.txt'
        self.manifest.write_text(''.join(
            f'{digit * 64}  hach_1.2.3_{platform}.tar.gz\n'
            for digit, platform in [('a', 'darwin_arm64'), ('b', 'darwin_amd64'), ('c', 'linux_amd64')]
        ))
        git(root, 'init', '--bare', '-b', 'main', 'remote')
        git(root, 'clone', 'remote', 'tap_repo')
        (root / 'tap_repo/Formula').mkdir()

    def run_step(self):
        workflow = (ROOT / '.github/workflows/release.yml').read_text()
        step = workflow.split('      - name: Render and Publish Homebrew Formula\n', 1)[1]
        script = textwrap.dedent(step.split('        run: |\n', 1)[1])
        return subprocess.run(['bash', '-c', script.replace('${{ github.ref_name }}', 'v1.2.3')],
                              cwd=self.root, text=True, capture_output=True)

    def test_publish_and_repeat(self):
        result = self.run_step()
        self.assertEqual(result.returncode, 0, result.stderr)
        remote = self.root / 'remote'
        before = git(remote, 'rev-parse', 'main')
        formula = git(remote, 'show', 'main:Formula/hach.rb')
        self.assertIn('on_linux do\n    depends_on arch: :x86_64', formula)
        for digest, archive in (line.split() for line in self.manifest.read_text().splitlines()):
            self.assertIn(f'/v1.2.3/{archive}"', formula)
            self.assertIn(f'sha256 "{digest}"', formula)
        self.assertEqual(self.run_step().returncode, 0)
        self.assertEqual(git(remote, 'rev-parse', 'main'), before)

    def test_missing_checksum_fails_before_commit(self):
        self.manifest.write_text(self.manifest.read_text().splitlines()[0])
        self.assertNotEqual(self.run_step().returncode, 0)
        self.assertEqual(git(self.root / 'remote', 'branch', '--list'), '')

    def test_rejected_push_fails(self):
        hook = self.root / 'remote/hooks/pre-receive'
        hook.write_text('#!/bin/sh\nexit 1\n')
        hook.chmod(0o755)
        self.assertNotEqual(self.run_step().returncode, 0)
        self.assertEqual(git(self.root / 'remote', 'branch', '--list'), '')


if __name__ == '__main__':
    unittest.main()
