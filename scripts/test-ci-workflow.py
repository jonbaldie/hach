#!/usr/bin/env python3
"""Exercise the CI receipt step and pin which successful jobs can publish each scope."""
import json
import os
from pathlib import Path
import re
import subprocess
import tempfile
import textwrap
import unittest

ROOT = Path(__file__).resolve().parents[1]
WORKFLOW = (ROOT / '.github/workflows/ci.yml').read_text()


class CoverageReceipts(unittest.TestCase):
    def test_publication_gates(self):
        jobs = dict(re.findall(r'^  ([\w-]+):\n(.*?)(?=^  [\w-]+:\n|\Z)',
                               WORKFLOW.split('\njobs:\n', 1)[1], re.M | re.S))
        scope = 'fromJSON(needs.plan.outputs.plan).scope'
        for name, dependencies, gate, artifact in [
            ('tested-tree', '[plan, lint, typecheck, build, scripts, test]',
             f"{scope} == 'full' && !needs.plan.outputs.reuse && "
             "(github.event_name != 'workflow_dispatch' || github.ref == 'refs/heads/main')",
             'pr-tree-'),
            ('version-only-tree', '[plan, scripts, test]',
             f"github.event_name == 'pull_request' && {scope} == 'version-only'", 'pr-version-only-tree-'),
        ]:
            with self.subTest(name=name):
                job = jobs[name]
                self.assertIn(f'    needs: {dependencies}\n', job)
                self.assertIn(f'    if: {gate}\n', job)
                self.assertIn('name: ' + artifact + '${{ fromJSON(needs.plan.outputs.plan).tree }}', job)

    def test_receipt_contains_the_tree_and_effective_plan(self):
        step = WORKFLOW.split('name: Record tested coverage\n', 1)[1]
        command = textwrap.dedent(step.split('        run: |\n', 1)[1].split('\n      - ', 1)[0])
        tree = subprocess.check_output(['git', 'rev-parse', 'HEAD^{tree}'], cwd=ROOT, text=True).strip()
        for planned in [tree, '0' * len(tree)]:
            with self.subTest(planned=planned), tempfile.TemporaryDirectory() as tmp:
                plan = {'scope': 'full', 'tree': planned, 'would_qualify': True}
                result = subprocess.run(['bash', '-eu', '-o', 'pipefail', '-c', command], cwd=ROOT,
                                        env=dict(os.environ, RUNNER_TEMP=tmp, CI_PLAN=json.dumps(plan)),
                                        capture_output=True)
                receipt = Path(tmp) / 'ci-receipt'
                if planned == tree:
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual((receipt / 'tested-tree').read_text(), tree + '\n')
                    self.assertEqual(json.loads((receipt / 'ci-plan.json').read_text()), plan)
                else:
                    self.assertNotEqual(result.returncode, 0)
                    self.assertFalse(receipt.exists())


if __name__ == '__main__':
    unittest.main()
