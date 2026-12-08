"""Look up a verified Actions run for the exact committed tree."""
from __future__ import annotations
import argparse
import json
import os
import re
import subprocess
import sys
from typing import Literal, TypedDict

from ci_version import Evidence, git, version_delta

FULL = 'pr-tree-'
FOCUSED = 'pr-version-only-tree-'
VERIFIER_PATHS = ('.github/workflows/ci.yml', '.github/actions/cabal',
                  'scripts/ci_plan.py', 'scripts/ci_hspec.py', 'scripts/ci_version.py',
                  'scripts/verified_pr_run.py', 'scripts/verified-pr-run.sh')
BOTH = {'plan', 'scripts', 'test (ubuntu-latest)', 'test (macos-15)'}
JOBS = {
    FULL: BOTH | {'tested-tree', 'lint', 'typecheck', 'build (ubuntu-latest)', 'build (macos-15)'},
    FOCUSED: BOTH | {'version-only-tree'},
}


def api(route):
    endpoint = f'repos/{os.environ["GITHUB_REPOSITORY"]}/{route}'
    return json.loads(subprocess.check_output(['gh', 'api', endpoint], timeout=30))


def oid(ref):
    return subprocess.check_output(['git', 'rev-parse', '--verify', ref], text=True).strip()


def positive_id(value):
    return type(value) is int and value > 0


def same_repo(repository):
    return (repository['full_name'] == os.environ['GITHUB_REPOSITORY']
            and repository['id'] == int(os.environ['GITHUB_REPOSITORY_ID']))


def merged_pr_run(run, commit):
    # GitHub can return no linked PRs after the head branch is deleted.
    linked = {item['number'] for item in run['pull_requests']}
    matches = [pr for pr in api(f'commits/{commit}/pulls')
               if pr['merged_at'] and positive_id(pr['number']) and pr['merge_commit_sha'] == commit
               and pr['base']['ref'] == 'main' and same_repo(pr['base']['repo'])
               and same_repo(pr['head']['repo']) and pr['head']['sha'] == run['head_sha']
               and run['head_branch'] and pr['head']['ref'] == run['head_branch']]
    return len(matches) == 1 and (not linked or matches[0]['number'] in linked)


def verified_run(ref, prefix, allow_main=False):
    commit = oid(ref)
    name = prefix + oid(ref + '^{tree}')
    for artifact in api(f'actions/artifacts?name={name}&per_page=10')['artifacts']:
        source = artifact['workflow_run']
        run_id = source['id']
        if (artifact['name'] != name or artifact['expired'] is not False
                or not positive_id(artifact['id']) or not positive_id(run_id)
                or not re.fullmatch(r'[0-9a-f]{40}', source['head_sha'])
                or source['head_repository_id'] != source['repository_id']
                or source['repository_id'] != int(os.environ['GITHUB_REPOSITORY_ID'])):
            continue
        route = f'actions/runs/{run_id}'
        run = api(route)
        if (run['id'] != run_id or run['head_sha'] != source['head_sha'] or not positive_id(run['run_attempt'])
                or run['path'].split('@')[0] != '.github/workflows/ci.yml'
                or run['status'] != 'completed' or run['conclusion'] != 'success'
                or not same_repo(run['repository']) or not same_repo(run['head_repository'])):
            continue
        if run['event'] == 'pull_request':
            if not merged_pr_run(run, commit):
                continue
            if prefix == FULL and git('ls-tree', '-z', commit, '--', *VERIFIER_PATHS) != git(
                    'ls-tree', '-z', commit + '^1', '--', *VERIFIER_PATHS):
                continue
        elif not (allow_main and prefix == FULL and run['event'] in ('push', 'workflow_dispatch')
                  and run['head_branch'] == 'main' and run['head_sha'] == commit):
            continue

        page = api(f"{route}/attempts/{run['run_attempt']}/jobs?per_page=100")
        jobs = page['jobs']
        if len(jobs) != page['total_count']:
            continue
        required = [job for job in jobs if job['name'] in JOBS[prefix]]
        passed = {job['name'] for job in required
                  if job['status'] == 'completed' and job['conclusion'] == 'success'}
        if passed != JOBS[prefix] or len(required) != len(passed):
            continue

        # The verifier uploads one tree receipt. Another job cannot vouch for
        # a different tree by uploading a second artifact under this prefix.
        artifacts = api(f'{route}/artifacts?per_page=100')
        receipts = [item for item in artifacts['artifacts'] if item['name'].startswith(prefix)]
        if (len(artifacts['artifacts']) == artifacts['total_count'] and len(receipts) == 1
                and receipts[0]['name'] == name and receipts[0]['id'] == artifact['id']
                and receipts[0]['expired'] is False):
            return run_id


class Receipt(TypedDict):
    scope: Literal['full', 'version-only']
    run: str
    evidence: Evidence | None


def lookup(*, full_base=False) -> Receipt | None:
    try:
        if oid('HEAD') != os.environ['GITHUB_SHA']:
            return None
        if not full_base and (os.environ['GITHUB_EVENT_NAME'] != 'push'
                              or os.environ['GITHUB_REF'] != 'refs/heads/main'):
            return None
        full = verified_run('HEAD^1' if full_base else 'HEAD', FULL, allow_main=full_base)
        if full:
            return Receipt(scope='full', run=str(full), evidence=None)
        if full_base or os.environ.get('HACH_VERSION_ONLY') != 'true':
            return None

        delta = version_delta('HEAD^1', 'HEAD')
        if delta is None:
            return None
        base_run = verified_run('HEAD^1', FULL, allow_main=True)
        if not base_run:
            return None
        focused = verified_run('HEAD', FOCUSED)
        if focused:
            evidence = Evidence(**delta, base_tree=oid('HEAD^1^{tree}'), full_run=str(base_run))
            return Receipt(scope='version-only', run=str(focused), evidence=evidence)
    except (OSError, subprocess.SubprocessError, ValueError, TypeError, KeyError, AttributeError) as error:
        print(f'CI receipt unavailable: {error}', file=sys.stderr)
    return None


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--full-base', choices=['HEAD^1'])
    receipt = lookup(full_base=bool(parser.parse_args().full_base))
    if receipt:
        print(receipt['run'])
