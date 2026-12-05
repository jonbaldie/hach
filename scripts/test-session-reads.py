#!/usr/bin/env python3
"""Check saved-session lookup through Hach's offline /goal status command."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


def write_pair(directory, sid):
    directory.mkdir(mode=0o700, parents=True, exist_ok=True)
    meta = directory / f"{sid}.meta.json"
    transcript = directory / f"{sid}.jsonl"
    meta.write_text(json.dumps({"id": sid, "created_at": "2026-01-01", "model": "fixture"}))
    transcript.write_text('{"role":"assistant","content":"saved reply"}\n')
    return meta, transcript


class SessionReads(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name).resolve()
        self.home = root / "home"
        self.workspace = root / "workspace"
        self.home.mkdir(mode=0o700)
        self.workspace.mkdir()
        missing = self.status("--session-id", "absent", success=False)
        self.assertIn("No stored session", missing)
        self.canonical, = (self.home / ".hach" / "sessions").iterdir()
        self.legacy = self.workspace / ".agents" / "sessions"
        self.older = self.workspace / ".agent" / "sessions"

    def status(self, *args, success):
        result = subprocess.run(
            [self.binary, "--print", "--output-format", "json", *args, "/goal"],
            env={"HOME": str(self.home), "PATH": os.environ["PATH"], "GHCRTS": "-N2"},
            cwd=self.workspace, stdin=subprocess.DEVNULL, capture_output=True,
            encoding="utf-8", timeout=10,
        )
        self.assertEqual(result.returncode, 0 if success else 1, (result.stdout, result.stderr))
        response = json.loads(result.stdout)
        return response["answer" if success else "error"]

    def refused(self, sid):
        error = self.status("--session-id", sid, success=False)
        self.assertNotIn("No stored session", error)

    def test_absence_allows_legacy_resume_without_copying_history(self):
        for store in (self.older, self.legacy):
            with self.subTest(store=store):
                write_pair(store, "legacy")
                self.assertIn("No goal set", self.status("--session-id", "legacy", success=True))
                self.assertFalse((self.canonical / "legacy.meta.json").exists())
                self.assertFalse((self.canonical / "legacy.jsonl").exists())
                shutil.rmtree(store)

    def test_discovery_skips_unrelated_malformed_metadata(self):
        write_pair(self.canonical, "valid")
        (self.canonical / "valid.goal.json").write_text('"selected valid session"')
        bad_meta, _ = write_pair(self.canonical, "bad")
        bad_meta.write_text("{")
        self.assertIn("selected valid session", self.status("--continue", success=True))
        self.refused("bad")

    def test_selected_corrupt_transcript_blocks_legacy_copy(self):
        write_pair(self.legacy, "selected")
        _, transcript = write_pair(self.canonical, "selected")
        with transcript.open("a") as out:
            out.write("private malformed line\n")
        for args in (("--continue",), ("--session-id", "selected")):
            with self.subTest(args=args):
                error = self.status(*args, success=False)
                self.assertIn("line 2", error)
                self.assertNotIn("private malformed line", error)

    def test_partial_or_dangling_canonical_pair_blocks_legacy(self):
        write_pair(self.legacy, "shadow")
        meta, transcript = write_pair(self.canonical, "shadow")
        transcript.unlink()
        self.refused("shadow")
        meta.rename(transcript)
        self.refused("shadow")
        transcript.unlink()
        for leaf in (meta, transcript):
            with self.subTest(leaf=leaf.name):
                leaf.symlink_to("missing")
                self.refused("shadow")
                leaf.unlink()

    def test_unsafe_legacy_directory_blocks_older_store(self):
        write_pair(self.older, "older")
        self.legacy.parent.mkdir()
        self.legacy.symlink_to("missing")
        self.refused("older")

    def test_selected_files_must_have_one_link(self):
        meta, transcript = write_pair(self.legacy, "linked")
        for leaf in (meta, transcript):
            with self.subTest(leaf=leaf.name):
                extra = self.workspace / "second-link"
                os.link(leaf, extra)
                self.refused("linked")
                extra.unlink()


if __name__ == "__main__":
    os.umask(0o077)
    if len(sys.argv) < 2:
        sys.exit("Usage: python3 scripts/test-session-reads.py /path/to/hach [unittest options]")
    SessionReads.binary = str(Path(sys.argv.pop(1)).resolve(strict=True))
    unittest.main()
