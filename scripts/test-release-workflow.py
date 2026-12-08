"""Exercise the release workflow locally; never invoke a publishing or cache action."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
FLOW = json.loads(subprocess.check_output([
    'ruby', '-ryaml', '-rjson', '-e', 'puts YAML.load_file(ARGV[0]).to_json',
    ROOT / '.github/workflows/release.yml']))
JOBS = FLOW['jobs']
PREP = JOBS['prepare']['steps']
BUILD = JOBS['build']['steps']
MATRIX = [('linux_amd64', 'ubuntu-24.04'), ('darwin_arm64', 'macos-15'), ('darwin_amd64', 'macos-15-intel')]


class ReleaseWorkflow(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        (self.root / 'scripts').mkdir()
        for script in ('release-store-key.py', 'check-release-version.py'):
            shutil.copy(ROOT / 'scripts' / script, self.root / 'scripts')
        self.package = self.root / 'hach.cabal'
        self.package.write_bytes(b'name: hach\nversion: 1.2.3.0\n')
        (self.root / 'cabal.project').write_bytes(b'packages: .\n')
        (self.root / 'cabal.project.freeze').write_bytes(b'constraints: any.foo ==1\n')

    def shell(self, step, **env):
        output = self.root / 'output'
        output.write_text('')
        result = subprocess.run(['bash', '-eo', 'pipefail', '-c', step['run']], cwd=self.root,
                                capture_output=True, text=True, env={**os.environ, **env, 'GITHUB_OUTPUT': str(output)})
        if result.returncode:
            raise ValueError(result.stderr)
        return dict(line.split('=', 1) for line in output.read_text().splitlines())

    def test_events(self):
        plan = next(s for s in PREP if s.get('id') == 'plan')
        self.assertEqual(plan['env']['REHEARSAL'], "${{ inputs.rehearsal && 'true' || 'false' }}")
        validate = next(s for s in PREP if s.get('name') == 'Validate release tag')
        for event, ref, rehearsal, mode in [
            ('pull_request', 'pull/1/merge', False, 'pr'),
            ('workflow_dispatch', 'heads/main', True, 'seed'),
            ('workflow_dispatch', 'heads/Main', True, 'rehearsal'),
            ('workflow_dispatch', 'heads/test', True, 'rehearsal'),
            ('workflow_dispatch', 'heads/main', False, None),
            ('workflow_dispatch', 'heads/v1.2.3', False, None),
            ('workflow_dispatch', 'tags/v1.2.3', True, None),
            ('workflow_dispatch', 'tags/v1.2.3.0', False, 'release'),
            ('push', 'tags/v1.2.3', False, 'release'),
            ('push', 'tags/v1.2.4', False, None),
            ('push', 'tags/v1.2.3-rc1', False, None),
            ('push', 'heads/main', True, None),
            ('pull_request_target', 'heads/main', False, None),
        ]:
            with self.subTest(event=event, ref=ref, rehearsal=rehearsal):
                def prepare():
                    out = self.shell(plan, GITHUB_EVENT_NAME=event, GITHUB_REF='refs/' + ref,
                                     REHEARSAL=str(rehearsal).lower(), CACHE_POLICY='warm')
                    if out['mode'] == 'release':
                        self.shell(validate, RELEASE_TAG=ref.split('/', 1)[1], RELEASE_REF_TYPE='tag')
                    return out
                if mode is None:
                    with self.assertRaises(ValueError):
                        prepare()
                    continue
                out = prepare()
                self.assertEqual(out['mode'], mode)
                self.assertEqual(out['cache_policy'], 'warm')
                self.assertEqual(out['version'], ref[6:] if mode == 'release' else '1.2.3.0')
                self.assertEqual([(p['platform'], p['os']) for p in json.loads(out['platforms'])],
                                 MATRIX[:1] if mode == 'pr' else MATRIX)

    def test_only_rehearsals_can_override_cache_policy(self):
        plan = next(s for s in PREP if s.get('id') == 'plan')
        self.assertEqual(plan['env']['CACHE_POLICY'], "${{ inputs.cache_policy || 'warm' }}")
        for policy in ['control', 'toolchain', 'cold', 'unexpected']:
            for ref, rehearsal in [('refs/tags/v1.2.3', 'false'), ('refs/heads/main', 'true'),
                                    ('refs/heads/trial', 'true')]:
                with self.subTest(policy=policy, ref=ref):
                    args = dict(GITHUB_EVENT_NAME='workflow_dispatch', GITHUB_REF=ref,
                                REHEARSAL=rehearsal, CACHE_POLICY=policy)
                    if rehearsal == 'true' and policy != 'unexpected':
                        self.assertEqual(self.shell(plan, **args)['cache_policy'], policy)
                    else:
                        with self.assertRaises(ValueError):
                            self.shell(plan, **args)

    def test_side_effect_gates(self):
        self.assertEqual(FLOW['permissions'], {'contents': 'read'})
        self.assertEqual([name for name, j in JOBS.items() if 'permissions' in j], ['publish'])
        self.assertEqual(JOBS['publish']['if'], "github.ref_type == 'tag' && needs.prepare.outputs.mode == 'release'")
        self.assertEqual(set(JOBS['publish']['needs']), {'prepare', 'build'})
        self.assertEqual(JOBS['tap']['needs'], 'publish')
        self.assertNotIn('if', JOBS['tap'])
        self.assertEqual(JOBS['prepare']['outputs']['mode'], '${{ steps.plan.outputs.mode }}')
        for name in ('Validate release tag', 'Check tap publication is configured'):
            self.assertEqual(next(s['if'] for s in PREP if s.get('name') == name), "steps.plan.outputs.mode == 'release'")
        caches = [s for s in BUILD if s.get('uses', '').startswith('actions/cache')]
        self.assertEqual([s['uses'] for s in caches], ['actions/cache/restore@v4'] * 2 + ['actions/cache/save@v4'] * 2)
        setup = next(s for s in BUILD if s.get('id') == 'setup')
        self.assertLess(BUILD.index(caches[0]), BUILD.index(setup))
        self.assertEqual(setup['with']['ghc-version'], '${{ env.GHC_VERSION }}')
        self.assertEqual(setup['with']['cabal-version'], '${{ env.CABAL_VERSION }}')
        build = next(s for s in BUILD if s.get('name') == 'Build executable')
        self.assertEqual(build['run'], 'cabal build exe:hach "$RELEASE_OPT"')
        self.assertEqual(caches[0]['if'], "env.CACHE_POLICY != 'control'")
        self.assertEqual(caches[1]['if'], "env.CACHE_POLICY == 'warm' || env.CACHE_POLICY == 'cold'")
        for restore, save, path, key, policy in zip(
            caches[:2], caches[2:], ['keys.outputs.ghc_dir', 'setup.outputs.cabal-store'], ['compiler', 'store'],
            ["(env.CACHE_POLICY == 'warm' || env.CACHE_POLICY == 'toolchain')", "env.CACHE_POLICY == 'warm'"],
        ):
            self.assertEqual(restore['with'], {'path': '${{ steps.' + path + ' }}', 'key': '${{ steps.keys.outputs.' + key + ' }}'})
            self.assertEqual(save['with'], restore['with'])
            self.assertEqual(save['if'], f"success() && needs.prepare.outputs.mode == 'seed' && {policy} && steps.{restore['id']}.outputs.cache-hit != 'true'")

    def test_cache_identity(self):
        keys = next(s for s in BUILD if s.get('id') == 'keys')
        env = {k: JOBS['build']['env'][k] for k in ('GHC_VERSION', 'CABAL_VERSION', 'RELEASE_OPT')}
        env.update(RUNNER_OS='macOS', RUNNER_ARCH='ARM64', ImageOS='macos15', GHCUP_INSTALL_BASE_PREFIX='/tools')

        def run(**changes):
            return self.shell(keys, **{**env, **changes})

        golden = run()
        self.assertEqual(golden, dict(compiler='ghc-v1-macOS-ARM64-macos15-9.12.1', ghc_dir='/tools/.ghcup/ghc/9.12.1',
                                     store='release-store-v1-macOS-ARM64-macos15-9.12.1-3.18.1.0-'
                                           '764b5717c258dabb075cdd4a037566f2ef5007a7a483cfe39432fec9009b9ef9'))
        for attr in env.keys() - {'GHCUP_INSTALL_BASE_PREFIX'}:
            with self.subTest(attr=attr):
                changed = run(**{attr: 'different'})
                self.assertNotEqual(changed['store'], golden['store'])
                self.assertEqual(changed['compiler'] == golden['compiler'], attr in ('CABAL_VERSION', 'RELEASE_OPT'))
        self.assertEqual(run(CACHE_POLICY='toolchain'), golden)
        for attempt in ('1', '2'):
            cold = run(CACHE_POLICY='cold', GITHUB_RUN_ID='123', GITHUB_RUN_ATTEMPT=attempt)
            for key in ('compiler', 'store'):
                self.assertEqual(cold[key], f'rehearsal-123-{attempt}-{golden[key]}')
            self.assertEqual(cold['ghc_dir'], golden['ghc_dir'])
        self.package.write_bytes(self.package.read_bytes().replace(b'1.2.3.0', b'1.2.4'))
        self.assertEqual(run(), golden)
        for name, extra in [('hach.cabal', b' '), ('cabal.project', b'\n'), ('cabal.project.freeze', b'\r\n')]:
            path = self.root / name
            before = path.read_bytes()
            path.write_bytes(before.rstrip(b'\n') + extra + b'\n')
            self.assertNotEqual(run()['store'], golden['store'])
            path.write_bytes(before)
        self.package.write_bytes(self.package.read_bytes() + b'Version: ambiguous\n')
        with self.assertRaises(ValueError):
            run()


if __name__ == '__main__':
    unittest.main()
