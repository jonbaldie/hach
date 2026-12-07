import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
GATE = ROOT / 'scripts/test-installed-hach.sh'


def fake_hach(path, status=0):
    path.write_text('#!/bin/sh\n'
                    'case "$1" in\n'
                    '  --version) echo "hach 1.2.3";;\n'
                    f'  --exec) echo hach-installed-smoke; exit {status};;\n'
                    '  *) exit 2;;\n'
                    'esac\n')
    path.chmod(0o755)


class InstalledHachGate(unittest.TestCase):
    def test_isolated_install_propagates_cli_failure_even_with_expected_output(self):
        with tempfile.TemporaryDirectory() as directory:
            artifact = Path(directory) / 'build'
            fake_hach(artifact)
            self.assertEqual(self.run_gate(artifact).returncode, 0)
            fake_hach(artifact, status=23)
            self.assertEqual(self.run_gate(artifact).returncode, 23)

    def test_on_path_requires_the_built_bytes(self):
        with tempfile.TemporaryDirectory() as directory:
            artifact = Path(directory) / 'build'
            installed = Path(directory) / 'hach'
            fake_hach(artifact)
            fake_hach(installed, status=23)
            env = dict(os.environ, PATH=f'{directory}:{os.environ["PATH"]}')
            self.assertEqual(self.run_gate('--on-path', artifact, env=env, cwd=directory).returncode, 1)
            fake_hach(installed)
            self.assertEqual(self.run_gate('--on-path', artifact, env=env, cwd=directory).returncode, 0)

    def run_gate(self, *args, env=None, cwd=ROOT):
        return subprocess.run([GATE, *args], cwd=cwd, env=env, capture_output=True, text=True)


if __name__ == '__main__':
    unittest.main()
