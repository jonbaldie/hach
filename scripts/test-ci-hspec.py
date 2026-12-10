#!/usr/bin/env python3
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

from ci_plan import CLI, plan


class HaskellImpact(unittest.TestCase):
    def setUp(self):
        temp = TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        patcher = patch('ci_hspec.ROOT', self.root)
        patcher.start()
        self.addCleanup(patcher.stop)
        for path, source in {
            'app/Main.hs': 'module Main where\nimport Hach.Core',
            'src/Hach/Core.hs': 'module Hach.Core where\nimport Hach.Leaf',
            'src/Hach/Leaf.hs': 'module Hach.Leaf where',
            'src/Hach/Pure.hs': 'module Hach.Pure where',
            'test/Spec.hs': 'module Main where\nimport CoreSpec\nimport PureSpec\nimport CliSpec\nimport Helper\nspecs = [("CoreSpec", ()), ("PureSpec", ()), ("CliSpec", ())]',
            'test/CoreSpec.hs': 'module CoreSpec where\nimport Hach.Core',
            'test/PureSpec.hs': 'module PureSpec where\nimport Hach.Pure',
            'test/CliSpec.hs': 'module CliSpec where\nimport Fixture',
            'test/Fixture.hs': 'module Fixture where\nbinary = "exe:hach"',
            'test/Helper.hs': 'module Helper where\nimport Fixture',
        }.items():
            file = self.root / path
            file.parent.mkdir(parents=True, exist_ok=True)
            file.write_text(source)

    def test_transitive_source_reaches_spec_and_cli_consumers(self):
        p = plan(['src/Hach/Leaf.hs'])
        self.assertEqual(p['specs'], ['CliSpec', 'CoreSpec'])
        self.assertEqual(set(p['cli']), set(CLI))
        self.assertTrue(p['build'])

    def test_library_outside_executable_does_not_run_cli(self):
        p = plan(['src/Hach/Pure.hs'])
        self.assertEqual(p['specs'], ['PureSpec'])
        self.assertFalse(p['cli'])

    def test_registry_edit_does_not_broaden_executable_selection(self):
        p = plan(['src/Hach/Pure.hs', 'test/Spec.hs'])
        self.assertEqual(p['specs'], ['*'])
        self.assertFalse(p['cli'])

    def test_fixture_and_spec_changes_select_union(self):
        p = plan(['test/Fixture.hs', 'test/CoreSpec.hs', 'test/CliSpec.hs'])
        self.assertEqual(p['specs'], ['CliSpec', 'CoreSpec'])
        self.assertFalse(p['cli'] or p['build'])

    def test_unparseable_registry_falls_back_to_full_run(self):
        runner = self.root / 'test/Spec.hs'
        runner.write_text('module Main where\nimport CoreSpec\nimport PureSpec\nimport CliSpec\nimport Helper')
        self.assertEqual(plan(['src/Hach/Core.hs'])['specs'], ['*'])

    def test_unregistered_runner_helper_is_not_selectable(self):
        # Helper is imported by the runner but not registered as a spec:
        # selecting it would make the runner die with unknown modules.
        p = plan(['test/Fixture.hs'])
        self.assertEqual(p['specs'], ['CliSpec'])

    def test_app_reaches_subprocess_specs_and_cli(self):
        p = plan(['app/Main.hs'])
        self.assertEqual(p['specs'], ['CliSpec'])
        self.assertEqual(set(p['cli']), set(CLI))

    def test_deleted_source_and_suite_entrypoint(self):
        p = plan(['src/Hach/Removed.hs'])
        self.assertEqual(p['specs'], ['*'])
        self.assertEqual(set(p['cli']), set(CLI))
        p = plan(['test/Spec.hs'])
        self.assertEqual(p['specs'], ['*'])
        self.assertFalse(p['cli'])

    def test_unusual_import_and_unknown_preprocessor(self):
        core = self.root / 'src/Hach/Core.hs'
        core.write_text('module Hach.Core where\nimport qualified {- outer {- nested -} comment -}\n  Hach.Leaf')
        self.assertEqual(plan(['src/Hach/Leaf.hs'])['specs'], ['CliSpec', 'CoreSpec'])
        core.write_text('module Hach.Core where\n#include "imports.h"')
        self.assertEqual(plan(['src/Hach/Leaf.hs'])['specs'], ['*'])

    def test_production_haskell_change_always_selects_complexity_spec(self):
        runner = self.root / 'test/Spec.hs'
        runner.write_text(
            'module Main where\nimport CoreSpec\nimport PureSpec\nimport CliSpec\n'
            'import Hach.ComplexitySpec\nimport Helper\n'
            'specs = [("CoreSpec", ()), ("PureSpec", ()), ("CliSpec", ()), ("Hach.ComplexitySpec", ())]'
        )
        comp = self.root / 'test/Hach/ComplexitySpec.hs'
        comp.parent.mkdir(parents=True, exist_ok=True)
        comp.write_text('module Hach.ComplexitySpec where')
        self.assertIn('Hach.ComplexitySpec', plan(['src/Hach/Pure.hs'])['specs'])
        self.assertIn('Hach.ComplexitySpec', plan(['app/Main.hs'])['specs'])
        self.assertNotIn('Hach.ComplexitySpec', plan(['test/PureSpec.hs'])['specs'])


if __name__ == '__main__':
    unittest.main()
