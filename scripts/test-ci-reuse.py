#!/usr/bin/env python3
"""Exercise the lookup and its jq filters with recorded-shape GitHub responses."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parent.parent


class CIReuse(unittest.TestCase):
    def lookup(self, *, merged=True, same_repo=True, conclusion='success',
               event='pull_request', path='.github/workflows/ci.yml', exact=True, api_error=False):
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            (d / 'gh').write_text('''#!/bin/bash
set -eu
case "$2" in
  */commits/abc/pulls) f=pr ;;
  *"name=pr-tree-$(git rev-parse 'HEAD^{tree}')&per_page=10") f=artifacts ;;
  */actions/runs/47) f=run ;;
  *) exit 2 ;;
esac
jq -r "$4" "$FIXTURE/$f"
''')
            (d / 'gh').chmod(0o755)
            (d / 'pr').write_text(json.dumps([{'merge_commit_sha': 'abc', 'merged_at': 'today' if merged else None, 'head': {'sha': 'def'}}]))
            (d / 'artifacts').write_text(json.dumps({'artifacts': [{'expired': False, 'workflow_run': {
                'head_repository_id': 1 if same_repo else 2, 'repository_id': 1,
                'head_sha': 'def' if exact else 'other', 'id': 47}}]}))
            if not api_error:
                (d / 'run').write_text(json.dumps(dict(event=event, path=path, conclusion=conclusion)))
            return subprocess.run(['bash', 'scripts/verified-pr-run.sh'], cwd=ROOT, capture_output=True,
                                  text=True, env=dict(os.environ, PATH=tmp + ':' + os.environ['PATH'],
                                                      FIXTURE=tmp, GITHUB_SHA='abc', GITHUB_REPOSITORY='owner/repo'))

    def test_exact_success(self):
        result = self.lookup()
        self.assertEqual((result.returncode, result.stdout.strip()), (0, '47'))

    def test_no_reuse(self):
        for params in [dict(merged=False), dict(same_repo=False), dict(conclusion='failure'),
                       dict(event='push'), dict(path='other.yml'), dict(exact=False), dict(api_error=True)]:
            with self.subTest(params=params):
                self.assertEqual(self.lookup(**params).stdout, '')


if __name__ == '__main__':
    unittest.main()
