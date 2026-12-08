#!/usr/bin/env python3
"""Exercise CI receipt lookup through Git, the gh CLI and the public verifier."""
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
REPO = 'owner/hach'
API = f'repos/{REPO}'
REPOSITORY = {'full_name': REPO, 'id': 15}
FULL = ['plan', 'lint', 'typecheck', 'build (ubuntu-latest)', 'build (macos-15)',
        'scripts', 'test (ubuntu-latest)', 'test (macos-15)', 'tested-tree']
FOCUSED = ['plan', 'scripts', 'test (ubuntu-latest)', 'test (macos-15)', 'version-only-tree']


class CIReuse(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.cwd = Path(tmp.name)
        self.git('init', '-b', 'main')
        self.git('config', 'user.email', 'ci@example.invalid')
        self.git('config', 'user.name', 'CI')
        self.cabal = self.cwd / 'hach.cabal'
        self.cabal.write_bytes(b'name: hach\nversion: 0.1.40\n')
        self.git('add', 'hach.cabal')
        self.git('commit', '-m', 'initial package')
        self.git('commit', '--allow-empty', '-m', 'base')
        self.base = self.git('rev-parse', 'HEAD')
        self.git('switch', '-c', 'pr')
        self.cabal.write_bytes(b'name: hach\nversion: 0.1.41\n')
        self.git('commit', '-am', 'patch')
        self.head = self.git('rev-parse', 'HEAD')
        self.git('switch', 'main')
        self.git('merge', '--no-ff', 'pr', '-m', 'merge')
        self.merge = self.git('rev-parse', 'HEAD')

        gh = self.cwd / 'gh'
        gh.write_text("""#!/bin/sh
[ "$1" = api ] && [ "$#" = 2 ] || exit 1
jq -ec --arg route "$2" '.[$route] // error("unavailable")' "$FIXTURE"
""")
        gh.chmod(0o755)
        self.responses = {}
        for ref in ('HEAD', 'HEAD^1'):
            tree = self.git('rev-parse', ref + '^{tree}')
            for prefix in ('pr-tree-', 'pr-version-only-tree-'):
                self.responses[f'{API}/actions/artifacts?name={prefix}{tree}&per_page=10'] = {'artifacts': []}
        self.env = dict(os.environ, PATH=str(self.cwd) + ':' + os.environ['PATH'],
                        FIXTURE=str(self.cwd / 'api.json'), GITHUB_REPOSITORY=REPO,
                        GITHUB_REPOSITORY_ID='15', GITHUB_SHA=self.merge, GITHUB_EVENT_NAME='push',
                        GITHUB_REF='refs/heads/main', HACH_VERSION_ONLY='true')
        self.env.pop('GITHUB_OUTPUT', None)

    def git(self, *args):
        return subprocess.check_output(['git', *args], cwd=self.cwd, text=True,
                                       stderr=subprocess.PIPE).strip()

    def receipt(self, run_id, ref='HEAD', focused=False, event='pull_request'):
        sha = self.git('rev-parse', ref)
        tree = self.git('rev-parse', ref + '^{tree}')
        name = ('pr-version-only-tree-' if focused else 'pr-tree-') + tree
        head = (self.head if ref == 'HEAD' else 'a' * 40) if event == 'pull_request' else sha
        pr = {'number': 10, 'merged_at': '2026-12-01T00:00:00Z', 'merge_commit_sha': sha,
              'head': {'sha': head, 'ref': 'branch', 'repo': REPOSITORY.copy()},
              'base': {'ref': 'main', 'repo': REPOSITORY.copy()}}
        self.responses[f'{API}/commits/{sha}/pulls'] = [pr] if event == 'pull_request' else []
        artifact = {'id': 100 + run_id, 'name': name, 'expired': False, 'workflow_run': {
            'id': run_id, 'head_sha': head, 'head_repository_id': 15, 'repository_id': 15}}
        self.responses[f'{API}/actions/artifacts?name={name}&per_page=10'] = {'artifacts': [artifact]}
        route = f'{API}/actions/runs/{run_id}'
        run = {'id': run_id, 'head_repository': REPOSITORY.copy(), 'repository': REPOSITORY.copy(),
               'event': event, 'head_branch': 'branch' if event == 'pull_request' else 'main',
               'head_sha': head, 'pull_requests': [{'number': 10}], 'status': 'completed',
               'conclusion': 'success', 'path': '.github/workflows/ci.yml', 'run_attempt': 1}
        self.responses[route] = run
        jobs = [{'name': job, 'conclusion': 'success', 'status': 'completed'}
                for job in (FOCUSED if focused else FULL)]
        self.responses[route + '/attempts/1/jobs?per_page=100'] = {'total_count': len(jobs), 'jobs': jobs}
        self.responses[route + '/artifacts?per_page=100'] = {'total_count': 1, 'artifacts': [artifact]}
        return artifact, run, jobs, pr

    def lookup(self, *args):
        Path(self.env['FIXTURE']).write_text(json.dumps(self.responses))
        result = subprocess.run(['bash', ROOT / 'scripts/verified-pr-run.sh', *args], cwd=self.cwd,
                                env=self.env, text=True, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        return result.stdout

    def test_legacy_full_pr_receipt(self):
        self.receipt(47)
        self.assertEqual(self.lookup(), '47\n')

    def test_completed_pr_run_without_listed_pull_requests(self):
        _, run, _, pr = self.receipt(47)
        run['pull_requests'] = []
        self.assertEqual(self.lookup(), '47\n')
        pr['head']['ref'] = 'different-branch'
        self.assertEqual(self.lookup(), '')

    def test_changed_verifier_cannot_attest_its_own_pr_tree(self):
        workflow = self.cwd / '.github/workflows/ci.yml'
        workflow.parent.mkdir(parents=True)
        workflow.write_text('name: Changed gates\n')
        self.git('add', str(workflow))
        self.git('commit', '-m', 'change CI verifier')
        self.env['GITHUB_SHA'] = self.git('rev-parse', 'HEAD')
        self.receipt(47)
        self.assertEqual(self.lookup(), '')

    def test_ambiguous_verifier_job(self):
        _, _, jobs, _ = self.receipt(47)
        jobs.append({'name': 'tested-tree', 'status': 'completed', 'conclusion': 'skipped'})
        self.responses[f'{API}/actions/runs/47/attempts/1/jobs?per_page=100']['total_count'] = len(jobs)
        self.assertEqual(self.lookup(), '')

    def test_partial_jobs_response_denies_reuse(self):
        self.receipt(47)
        page = self.responses[f'{API}/actions/runs/47/attempts/1/jobs?per_page=100']
        page['total_count'] += 1
        self.assertEqual(self.lookup(), '')
        del page['total_count']
        self.assertEqual(self.lookup(), '')

    def test_push_plan_reports_reused_scope_and_provenance(self):
        self.receipt(48, 'HEAD^1')
        self.receipt(49, focused=True)
        Path(self.env['FIXTURE']).write_text(json.dumps(self.responses))
        plan = json.loads(subprocess.check_output(['python3', ROOT / 'scripts/ci_plan.py'],
                                                  cwd=self.cwd, env=self.env, text=True))
        self.assertEqual((plan['scope'], plan['reuse'], plan['evidence']['full_run']),
                         ('version-only', '49', '48'))
        self.assertEqual(plan['runners'], [])

    def test_full_base_from_pr_or_push(self):
        for event in ('pull_request', 'push', 'workflow_dispatch'):
            with self.subTest(event=event):
                self.receipt(48, 'HEAD^1', event=event)
                self.assertEqual(self.lookup('--full-base', 'HEAD^1'), '48\n')

    def test_malformed_unavailable_or_conflicting_evidence(self):
        artifact, run, jobs, pr = self.receipt(47)
        for obj, fields in [
                (artifact, {'id': [False, None], 'expired': [True, None], 'name': ['pr-tree-wrong']}),
                (artifact['workflow_run'], {'head_repository_id': [16, None], 'repository_id': [16],
                                            'head_sha': ['another-head'], 'id': ['47', False]}),
                (run, {'path': ['.github/workflows/release.yml'], 'status': ['in_progress'],
                       'event': ['push', 'workflow_dispatch'], 'conclusion': ['skipped', 'failure', None],
                       'pull_requests': [None, [{'number': 12}]], 'head_sha': ['another-head']}),
                (run['repository'], {'full_name': ['other/hach'], 'id': [16]}),
                (run['head_repository'], {'full_name': ['other/hach'], 'id': [16]}),
                (pr, {'merged_at': [None], 'merge_commit_sha': [self.base]}),
                (pr['head'], {'sha': ['another-head']}),
                (pr['head']['repo'], {'id': [16]}),
                (pr['base'], {'ref': ['other']}),
                (pr['base']['repo'], {'full_name': ['other/hach']}),
        ]:
            for key, invalid in fields.items():
                for value in invalid:
                    with self.subTest(field=key, invalid=value):
                        old = obj[key]
                        obj[key] = value
                        self.assertEqual(self.lookup(), '')
                        obj[key] = old
        for job in jobs:
            with self.subTest(skipped=job['name']):
                job['conclusion'] = 'skipped'
                self.assertEqual(self.lookup(), '')
                job['conclusion'] = 'success'
        run_artifacts = self.responses[f'{API}/actions/runs/47/artifacts?per_page=100']
        run_artifacts['total_count'] = 2
        self.assertEqual(self.lookup(), '')
        run_artifacts['artifacts'].append(dict(artifact, name='pr-tree-other', id=9999))
        self.assertEqual(self.lookup(), '')

    def test_missing_pr_head_on_both_responses_denies_reuse(self):
        artifact, run, _, pr = self.receipt(47)
        run['head_sha'] = artifact['workflow_run']['head_sha'] = pr['head']['sha'] = None
        self.assertEqual(self.lookup(), '')

    def test_missing_api_data_denies_reuse(self):
        artifact, run, jobs, _ = self.receipt(47)
        for data, key in ((artifact, 'expired'), (run, 'head_repository'), (jobs[-1], 'conclusion')):
            value = data.pop(key)
            self.assertEqual(self.lookup(), '')
            data[key] = value
        del self.responses[f'{API}/actions/runs/47/attempts/1/jobs?per_page=100']
        self.assertEqual(self.lookup(), '')

    def test_untrusted_push_or_stale_checkout(self):
        self.receipt(47)
        for key, value in [('GITHUB_SHA', self.base), ('GITHUB_EVENT_NAME', 'pull_request'),
                           ('GITHUB_REF', 'refs/heads/feature'), ('GITHUB_REPOSITORY_ID', '16')]:
            old = self.env[key]
            self.env[key] = value
            self.assertEqual(self.lookup(), '')
            self.env[key] = old

    def test_full_push_base_must_be_main_exact_commit_and_full_jobs(self):
        _, run, jobs, _ = self.receipt(48, 'HEAD^1', event='push')
        for key, value in [('head_branch', 'other'), ('head_sha', self.head)]:
            old = run[key]
            run[key] = value
            self.assertEqual(self.lookup('--full-base', 'HEAD^1'), '')
            run[key] = old
        jobs[:] = [job for job in jobs if job['name'] != 'tested-tree']
        self.responses[f'{API}/actions/runs/48/attempts/1/jobs?per_page=100']['total_count'] = len(jobs)
        self.assertEqual(self.lookup('--full-base', 'HEAD^1'), '')

    def test_focused_postmerge_requires_enabled_mode_genuine_jobs_and_current_full_base(self):
        _, _, jobs, _ = self.receipt(49, focused=True)
        self.assertEqual(self.lookup(), '')
        self.receipt(48, 'HEAD^1', focused=True)
        self.assertEqual(self.lookup(), '')
        self.assertEqual(self.lookup('--full-base', 'HEAD^1'), '')
        self.receipt(48, 'HEAD^1')
        self.assertEqual(self.lookup(), '49\n')
        for job in jobs:
            with self.subTest(skipped=job['name']):
                job['conclusion'] = 'skipped'
                self.assertEqual(self.lookup(), '')
                job['conclusion'] = 'success'
        self.env['HACH_VERSION_ONLY'] = 'false'
        self.assertEqual(self.lookup(), '')

    def test_focused_label_cannot_narrow_modified_source_or_stale_tree(self):
        self.receipt(48, 'HEAD^1')
        self.receipt(49, focused=True)
        extra = self.cwd / 'Extra.hs'
        extra.write_text('module Extra where\n')
        self.git('add', 'Extra.hs')
        self.git('commit', '--amend', '--no-edit')
        self.env['GITHUB_SHA'] = self.git('rev-parse', 'HEAD')
        tree = self.git('rev-parse', 'HEAD^{tree}')
        self.responses[f'{API}/actions/artifacts?name=pr-tree-{tree}&per_page=10'] = {'artifacts': []}
        self.assertEqual(self.lookup(), '')
        self.receipt(49, focused=True)
        self.assertEqual(self.lookup(), '')

    def test_stale_base_commit_with_identical_trees(self):
        self.receipt(48, 'HEAD^1')
        self.receipt(49, focused=True)
        self.assertEqual(self.lookup(), '49\n')
        candidate = self.git('rev-parse', 'HEAD^{tree}')
        self.git('switch', '-c', 'new-base', self.base)
        self.git('commit', '--allow-empty', '-m', 'different first parent, same tree')
        new_base = self.git('rev-parse', 'HEAD')
        new_merge = self.git('commit-tree', candidate, '-p', new_base, '-p', self.head, '-m', 'merge')
        self.git('checkout', '--detach', new_merge)
        self.env['GITHUB_SHA'] = new_merge
        self.receipt(49, focused=True)
        self.assertEqual(self.lookup(), '')
        self.receipt(50, 'HEAD^1')
        self.assertEqual(self.lookup(), '49\n')

    def test_planner_uses_receipt_for_its_checked_out_first_parent(self):
        artifact, _, _, _ = self.receipt(48, 'HEAD^1')
        (self.cwd / 'scripts').symlink_to(ROOT / 'scripts', target_is_directory=True)
        event = self.cwd / 'event.json'
        event.write_text(json.dumps({'pull_request': {'head': {'repo': REPOSITORY, 'sha': self.head},
                                                       'base': {'repo': REPOSITORY, 'sha': self.base, 'ref': 'main'}}}))
        self.env.update(GITHUB_EVENT_NAME='pull_request', GITHUB_EVENT_PATH=str(event),
                        GITHUB_REF='refs/pull/11/merge')
        def select():
            Path(self.env['FIXTURE']).write_text(json.dumps(self.responses))
            result = subprocess.check_output(['python3', 'scripts/ci_plan.py', '--base', 'HEAD^1'],
                                             cwd=self.cwd, env=self.env, text=True)
            return json.loads(result)

        plan = select()
        self.assertEqual((plan['scope'], plan['would_qualify'], plan['evidence']['full_run']),
                         ('version-only', True, '48'))
        self.assertEqual(plan['evidence']['base_tree'], self.git('rev-parse', 'HEAD^1^{tree}'))
        self.assertEqual(plan['tree'], self.git('rev-parse', 'HEAD^{tree}'))
        artifact['expired'] = True
        fallback = select()
        self.assertEqual((fallback['scope'], fallback['would_qualify']), ('full', False))


if __name__ == '__main__':
    unittest.main()
