#!/usr/bin/env python3
"""The nofollow guard rejects the open that still followed a symlink."""
import unittest
from pathlib import Path

from check_nofollow import violations, scan

ROOT = Path(__file__).resolve().parent.parent

# src/Hach/Memory.hs created CLAUDE.md with O_EXCL and no O_NOFOLLOW, so a
# symlink at that path was followed. The same omission was closed, one call
# at a time, for credentials, sessions, goal trust, and the ChatGPT lock
# (#310, #323).
HISTORICAL_INIT = """
createExclusiveFile target =
  bracket
    (openFd target WriteOnly (defaultFileFlags { creat = Just 0o644, exclusive = True }) >>= fdToHandle)
    hClose
    (\\handle -> TIO.hPutStr handle claudeInstructionsTemplate)
"""


class NofollowGuard(unittest.TestCase):
    def test_historical_init_open_is_rejected(self):
        found = violations("src/Hach/Memory.hs", HISTORICAL_INIT)
        self.assertEqual(len(found), 1)
        self.assertIn("nofollow = True", found[0])
        self.assertIn("#310", found[0])

    def test_a_nofollow_update_is_accepted(self):
        source = "flags = defaultFileFlags { creat = Just 0o644, exclusive = True, nofollow = True }\n"
        self.assertEqual(violations("src/Hach/Memory.hs", source), [])

    def test_a_bare_default_flag_set_is_rejected(self):
        found = violations("src/Hach/Memory.hs", "openFd path ReadOnly defaultFileFlags\n")
        self.assertTrue(found)
        self.assertIn("nofollow = True", found[0])

    def test_importing_the_name_is_not_an_open(self):
        source = "import System.Posix.IO (defaultFileFlags, nofollow, openFd)\n"
        self.assertEqual(violations("src/Hach/UserData.hs", source), [])

    def test_comments_are_ignored(self):
        source = "-- defaultFileFlags { creat = Just 0o644 }\nflags = defaultFileFlags { nofollow = True }\n"
        self.assertEqual(violations("src/Hach/Memory.hs", source), [])

    def test_current_tree(self):
        self.assertEqual(scan(ROOT), [])


if __name__ == "__main__":
    unittest.main()
