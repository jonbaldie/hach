#!/usr/bin/env python3
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

from ci_hspec import selected_specs


SUBPROCESS_SPECS = (
    "Hach.CLISpec",
    "Hach.InferenceCliSpec",
    "Hach.InferenceTuiSpec",
)
FIXTURE_IMPORTERS = (
    *SUBPROCESS_SPECS,
    "Hach.HooksSpec",
    "Hach.InterpreterIOSpec",
    "Hach.TUISpec",
)


class HspecSelection(unittest.TestCase):
    def test_changed_spec_selects_itself(self):
        self.assertEqual(selected_specs(["test/Hach/EnvSpec.hs"]), ["Hach.EnvSpec"])

    def test_changed_library_module_selects_importers(self):
        specs = selected_specs(["src/Hach/Env.hs"])
        self.assertIn("Hach.EnvSpec", specs)
        self.assertNotIn("Hach.TypesSpec", specs)

    def test_changed_library_module_reaches_transitive_and_executable_consumers(self):
        specs = selected_specs(["src/Hach/Clipboard.hs"])
        self.assertIn("Hach.TUISpec", specs)
        for spec in SUBPROCESS_SPECS:
            self.assertIn(spec, specs)
        self.assertNotIn("Hach.EnvSpec", specs)

    def test_changed_fixture_selects_its_test_importers(self):
        self.assertCountEqual(
            selected_specs(["test/Hach/InferenceFixture.hs"]),
            FIXTURE_IMPORTERS,
        )

    def test_changed_app_selects_its_subprocess_consumers(self):
        self.assertCountEqual(selected_specs(["app/Main.hs"]), FIXTURE_IMPORTERS)

    def test_combines_changes_without_duplicates(self):
        paths = ["test/Hach/EnvSpec.hs", "app/Main.hs", "test/Hach/CLISpec.hs"]
        specs = selected_specs(paths)
        self.assertCountEqual(specs, [*selected_specs(["app/Main.hs"]), "Hach.EnvSpec"])
        self.assertEqual(selected_specs(paths[::-1]), specs)

    def test_unknown_deleted_or_suite_entrypoint_selects_everything(self):
        for path in ("test-integration/IntegrationSpec.hs", "src/Hach/Removed.hs", "test/Spec.hs"):
            with self.subTest(path=path):
                self.assertEqual(selected_specs(["test/Hach/EnvSpec.hs", path]), ["*"])

    def test_empty_haskell_diff_selects_nothing(self):
        self.assertEqual(selected_specs([]), [])

    def test_unusual_import_keeps_dependency_and_preprocessor_falls_back(self):
        with TemporaryDirectory() as directory, patch("ci_hspec.ROOT", Path(directory)):
            root = Path(directory)
            sources = {
                "app/Main.hs": "module Main where\n",
                "src/Hach/Leaf.hs": "module Hach.Leaf where\n",
                "test/Spec.hs": "module Main where\nimport qualified Hach.LeafSpec\n",
                "test/Hach/LeafSpec.hs": (
                    "module Hach.LeafSpec where\n"
                    "import qualified {- outer {- nested -} comment -}\n"
                    "  Hach.Leaf\n"
                ),
            }
            for path, source in sources.items():
                file = root / path
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text(source, encoding="utf-8")

            self.assertEqual(selected_specs(["src/Hach/Leaf.hs"]), ["Hach.LeafSpec"])
            (root / "test/Hach/LeafSpec.hs").write_text(
                'module Hach.LeafSpec where\n#include "imports.h"\n',
                encoding="utf-8",
            )
            self.assertEqual(selected_specs(["test/Hach/LeafSpec.hs"]), ["*"])


if __name__ == "__main__":
    unittest.main()
