#!/usr/bin/env python3
"""Replay a lost publish acknowledgement and refuse an existing different release."""
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().with_name('publish-release.sh')


class ReleaseRetry(unittest.TestCase):
    def test_publication_states(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dist = root / 'dist'
            dist.mkdir()
            name = 'hach_1.2.3_linux_amd64.tar.gz'
            (dist / name).write_bytes(b'archive')
            (dist / 'checksums.txt').write_text(f'{hashlib.sha256(b"archive").hexdigest()}  {name}\n')
            remote = root / 'remote'
            shutil.copytree(dist, remote)
            (root / 'gh').write_text('''#!/bin/bash
set -eu
case "$2" in
 view) cat ../metadata ;;
 create) printf '%s\\n' "$@" > ../created ;;
 download) cp ../remote/* "$5/" ;;
 *) exit 3 ;;
esac
''')
            (root / 'gh').chmod(0o755)

            def publish():
                return subprocess.run(['bash', str(SCRIPT), 'v1.2.3'], cwd=dist, capture_output=True,
                                      env=dict(os.environ, PATH=tmp + ':' + os.environ['PATH'])).returncode

            self.assertEqual(publish(), 0)
            args = (root / 'created').read_text().splitlines()
            self.assertIn('--generate-notes', args)
            notice = args[args.index('--notes') + 1]
            self.assertIn('before installing', notice)
            self.assertIn('/v1.2.3/README.md#configuration', notice)
            (root / 'created').unlink()
            metadata = dict(isDraft=False, isPrerelease=False, assets=[{'name': p.name} for p in dist.iterdir()])
            (root / 'metadata').write_text(json.dumps(metadata))
            self.assertNotEqual(publish(), 0)
            metadata['body'] = notice + '\n\nGenerated release notes'
            (root / 'metadata').write_text(json.dumps(metadata))
            self.assertEqual(publish(), 0)
            (remote / name).write_bytes(b'different archive')
            self.assertNotEqual(publish(), 0)
            (remote / name).write_bytes(b'archive')
            (root / 'metadata').write_text(json.dumps(dict(metadata, isDraft=True)))
            self.assertNotEqual(publish(), 0)
            (root / 'metadata').write_text(json.dumps(dict(metadata, assets=[])))
            self.assertNotEqual(publish(), 0)
            self.assertFalse((root / 'created').exists())


if __name__ == '__main__':
    unittest.main()
