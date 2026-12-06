#!/usr/bin/env python3
"""The shell-group guard rejects the calls that left child processes behind."""
import unittest
from pathlib import Path

from check_shell_groups import shell_lines, violations, scan

ROOT = Path(__file__).resolve().parent.parent

# The calls removed from Skills.hs and Hooks.hs. Each one started a shell
# with no process group, so a timeout or SIGTERM killed only the shell
# (#220, #325, #406).
HISTORICAL_SKILL = """
processLine line
  | "!" `T.isPrefixOf` T.stripStart line = do
      let cmd = T.unpack (T.drop 1 (T.stripStart line))
          procSpec = (shell cmd) { cwd = Just root }
      res <- try (readCreateProcessWithExitCode procSpec "")
"""

HISTORICAL_HOOK = """
HookCommand cmd -> do
  let inputStr = T.unpack (TE.decodeUtf8 (BSL.toStrict (Aeson.encode payload)))
      procSpec = (shell (T.unpack cmd)) { cwd = Just root }
  res <- trySync (readCreateProcessWithExitCode procSpec inputStr)
"""


class ShellGroupGuard(unittest.TestCase):
    def test_historical_skill_and_hook_calls_are_rejected(self):
        for path, source in (
            ("src/Hach/Skills.hs", HISTORICAL_SKILL),
            ("src/Hach/Hooks.hs", HISTORICAL_HOOK),
        ):
            with self.subTest(path=path):
                found = violations(path, source)
                self.assertTrue(found, source)
                self.assertIn("runWorkspaceCommand", found[0])
                self.assertIn("#220", found[0])

    def test_comments_strings_and_imports_are_not_calls(self):
        source = """
import System.Process
  ( shell
  )
-- (shell cmd) stays in the comment
message = "do not call shell here"
"""
        self.assertEqual(shell_lines(source), [])

    def test_allowed_runner_must_kill_the_group(self):
        bare = "spawn = (shell cmd) { cwd = Just root }\n"
        self.assertTrue(violations("src/Hach/Tasks.hs", bare))
        grouped = bare + "sh = procSpec { create_group = True }\n"
        self.assertEqual(violations("src/Hach/Tasks.hs", grouped), [])

    def test_current_tree_has_no_stray_shell_calls(self):
        self.assertEqual(scan(ROOT), [])


if __name__ == "__main__":
    unittest.main()
