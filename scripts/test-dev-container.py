import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


class DevContainer(unittest.TestCase):
    def test_noninteractive_launch_preserves_arguments_and_caps_resources(self):
        with tempfile.TemporaryDirectory() as directory:
            docker = Path(directory) / 'docker'
            docker.write_text('#!/bin/sh\nprintf "%s\\n" "$@"\n')
            docker.chmod(0o755)
            env = dict(os.environ, PATH=f'{directory}:{os.environ["PATH"]}')
            args = subprocess.check_output(
                [ROOT / 'scripts/dev-container.sh', 'printf', 'two words'],
                env=env, cwd=ROOT / 'scripts', stdin=subprocess.DEVNULL, text=True,
            ).splitlines()
        self.assertEqual(args, ['run', '--cpus=2', '--memory=2g', '-i', '--rm',
                                '-v', f'{ROOT}:/workspace', 'hach:dev', 'printf', 'two words'])


if __name__ == '__main__':
    unittest.main()
