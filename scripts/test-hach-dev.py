#!/usr/bin/env python3
"""Exercise the public hach-dev launcher with an unmodified Hach executable."""

from contextlib import contextmanager
import errno
import json
import os
from pathlib import Path
import pty
import select
import signal
import subprocess
import sys
import tempfile
import time
import unittest


LAUNCHER = Path(__file__).with_name("hach-dev").resolve()


class HachDev(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.state = self.root / "state"
        self.env = os.environ.copy()
        self.env.update(HACH_DEV_BIN=self.binary, XDG_STATE_HOME=str(self.state), GHCRTS="-N2",
                        HOME=str(self.root), XDG_CONFIG_HOME=str(self.root / "config"))

    def logs(self):
        files = list((self.state / "hach/dev-runs").glob("*.jsonl"))
        self.assertEqual(len(files), 1, files)
        self.assertEqual(files[0].stat().st_mode & 0o777, 0o600)
        return files[0], [json.loads(line) for line in files[0].read_text().splitlines()]

    def test_version_and_private_record(self):
        result = subprocess.run([LAUNCHER, "--version"], cwd=self.root, env=self.env,
                                capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(result.stdout.startswith("hach "), result.stdout)
        _, events = self.logs()
        self.assertEqual([event["event"] for event in events], ["start", "result"])
        self.assertEqual(events[0]["executable"], self.binary)
        self.assertEqual(events[1]["outcome"], {"exit": 0})
        for event in events:
            self.assertIn("time", event)

    def test_cli_matches_unwrapped_hach(self):
        (self.root / "cwd marker").touch()
        env = dict(self.env, HACH_DEV_TEST_VALUE="value with spaces")
        for args in (["--version"], ["--help"], ["--unknown-hach-dev-test-flag"],
                     ["--exec", 'test -f "cwd marker" || exit 99; '
                      'printf "%s\\n" "$HACH_DEV_TEST_VALUE"; printf "err\\n" >&2; exit 17'],
                     ["--exec", "exit 137"]):
            with self.subTest(args=args):
                options = dict(cwd=self.root, env=env, capture_output=True, timeout=20)
                plain = subprocess.run([self.binary, *args], **options)
                wrapped = subprocess.run([LAUNCHER, *args], **options)
                self.assertEqual((wrapped.returncode, wrapped.stdout, wrapped.stderr),
                                 (plain.returncode, plain.stdout, plain.stderr))
                path, events = self.logs()
                self.assertEqual([event["event"] for event in events], ["start", "result"])
                self.assertEqual(events[1]["outcome"], {"exit": plain.returncode})
                path.unlink()

    def test_does_not_record_arguments_environment_or_output(self):
        env = dict(self.env, HACH_DEV_TEST_SECRET="private-env-value")
        command = 'printf "private-stdout\\n"; printf "private-stderr\\n" >&2'
        result = subprocess.run([LAUNCHER, "--exec", command], cwd=self.root, env=env,
                                capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("private-stdout", result.stdout)
        self.assertIn("private-stderr", result.stderr)
        path, _ = self.logs()
        content = path.read_text()
        for value in ("private-env-value", "private-stdout", "private-stderr", "--exec", str(self.root)):
            self.assertNotIn(value, content)

    def test_removed_cwd_records_the_exit_for_each_cli_intent(self):
        gone = self.root / "removed-cwd"

        def remove_cwd():
            os.chdir(gone)
            os.rmdir(gone)

        for args, exit_code in ((["--version"], 0), (["--exec", "printf unexpected"], 1)):
            with self.subTest(args=args):
                gone.mkdir()
                result = subprocess.run([LAUNCHER, *args], env=self.env, preexec_fn=remove_cwd,
                                        capture_output=True, text=True, timeout=20)
                self.assertEqual(result.returncode, exit_code, result.stderr)
                if exit_code == 0:
                    self.assertTrue(result.stdout.startswith("hach "), result.stdout)
                    self.assertEqual(result.stderr, "")
                else:
                    self.assertEqual(result.stdout, "")
                    self.assertIn("working directory", result.stderr.lower())
                    self.assertNotIn("Uncaught exception", result.stderr)
                path, events = self.logs()
                self.assertEqual([event["event"] for event in events], ["start", "result"])
                self.assertEqual(events[1]["outcome"], {"exit": exit_code})
                path.unlink()

    def test_missing_executable(self):
        env = dict(self.env, HACH_DEV_BIN=str(self.root / "missing-hach"))
        result = subprocess.run([LAUNCHER, "--version"], env=env, capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 127)
        self.assertIn("cannot launch", result.stderr)
        _, events = self.logs()
        self.assertEqual(events[1]["outcome"], {"launch_error": errno.ENOENT})

    def test_unwritable_state_does_not_hide_exit(self):
        env = dict(self.env, XDG_STATE_HOME="/dev/null/not-a-directory")
        result = subprocess.run([LAUNCHER, "--version"], env=env, capture_output=True, text=True, timeout=20)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("could not record run", result.stderr)
        self.assertIn("hach", result.stdout.lower())

    def test_broken_stderr_does_not_prevent_launch(self):
        env = dict(self.env, XDG_STATE_HOME="/dev/null/not-a-directory")
        with self.broken_pipe() as stderr:
            result = subprocess.run([LAUNCHER, "--version"], env=env, stdout=subprocess.PIPE,
                                    stderr=stderr, text=True, timeout=20)
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.stdout.startswith("hach "), result.stdout)

    def test_broken_stderr_does_not_hide_launch_failure(self):
        env = dict(self.env, HACH_DEV_BIN=str(self.root / "missing-hach"))
        with self.broken_pipe() as stderr:
            result = subprocess.run([LAUNCHER], env=env, stderr=stderr, timeout=20)
        self.assertEqual(result.returncode, 127)
        _, events = self.logs()
        self.assertEqual(events[1]["outcome"], {"launch_error": errno.ENOENT})

    def test_closed_stderr_does_not_corrupt_launch_record(self):
        env = dict(self.env, HACH_DEV_BIN=str(self.root / "missing-hach"))
        for closed_fds in ((2,), (0, 2)):
            with self.subTest(closed_fds=closed_fds):
                def close_standard_fds():
                    for fd in closed_fds:
                        os.close(fd)

                result = subprocess.run([LAUNCHER], env=env, capture_output=True,
                                        preexec_fn=close_standard_fds, timeout=5)
                self.assertEqual(result.returncode, 127)
                self.assertEqual(result.stderr, b"")
                path, events = self.logs()
                self.assertEqual([event["event"] for event in events], ["start", "result"])
                self.assertEqual(events[1]["outcome"], {"launch_error": errno.ENOENT})
                path.unlink()

    def test_full_stderr_does_not_prevent_launch(self):
        env = dict(self.env, XDG_STATE_HOME="/dev/null/not-a-directory")
        with self.full_pipe() as stderr:
            result = subprocess.run([LAUNCHER, "--version"], env=env, stdout=subprocess.PIPE,
                                    stderr=stderr, timeout=5)
            self.assertTrue(os.get_blocking(stderr))
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.stdout.startswith(b"hach "), result.stdout)

    def test_full_stderr_does_not_hide_launch_failure(self):
        env = dict(self.env, HACH_DEV_BIN=str(self.root / "missing-hach"))
        with self.full_pipe() as stderr:
            result = subprocess.run([LAUNCHER], env=env, stderr=stderr, timeout=5)
        self.assertEqual(result.returncode, 127)
        _, events = self.logs()
        self.assertEqual(events[1]["outcome"], {"launch_error": errno.ENOENT})

    @staticmethod
    @contextmanager
    def full_pipe():
        read_end, write_end = os.pipe()
        try:
            os.set_blocking(write_end, False)
            for size in (4096, 1):
                try:
                    while True:
                        os.write(write_end, b"x" * size)
                except BlockingIOError:
                    pass
            os.set_blocking(write_end, True)
            yield write_end
        finally:
            os.close(write_end)
            os.close(read_end)

    @staticmethod
    def broken_pipe():
        read_end, write_end = os.pipe()
        os.close(read_end)
        return os.fdopen(write_end, "wb")

    def test_sigkill_child_records_raw_signal(self):
        process, child = self.blocked_hach()
        os.kill(child, signal.SIGKILL)
        self.assertEqual(process.wait(timeout=20), 128 + signal.SIGKILL)
        _, events = self.logs()
        self.assertEqual(events[1]["outcome"], {"signal": signal.SIGKILL})

    def test_group_sigint_keeps_the_recorder_alive(self):
        process, _ = self.blocked_hach()
        os.killpg(process.pid, signal.SIGINT)
        status = process.wait(timeout=20)
        _, events = self.logs()
        outcome = events[1]["outcome"]
        self.assertNotEqual(status, 0)
        self.assertEqual(status, 128 + outcome["signal"] if "signal" in outcome else outcome["exit"])

    def test_lost_recorder_leaves_only_start(self):
        process, _ = self.blocked_hach()
        self.stop_group(process)
        self.assertEqual(process.returncode, -signal.SIGKILL)
        _, events = self.logs()
        self.assertEqual([event["event"] for event in events], ["start"])

    def blocked_hach(self):
        master, slave = pty.openpty()
        self.addCleanup(os.close, master)
        self.addCleanup(os.close, slave)
        process = subprocess.Popen([LAUNCHER, "--no-tui"], cwd=self.root, env=self.env,
                                   stdin=subprocess.PIPE, stdout=slave, stderr=slave,
                                   start_new_session=True)
        self.addCleanup(process.stdin.close)
        self.addCleanup(self.stop_group, process)
        output = b""
        deadline = time.monotonic() + 15
        while b"Enter your task/request:" not in output:
            ready, _, _ = select.select([master], [], [], max(0, deadline - time.monotonic()))
            self.assertTrue(ready, output)
            output += os.read(master, 4096)
            self.assertLess(time.monotonic(), deadline, output)
        rows = subprocess.check_output(["ps", "-ax", "-o", "pid=,ppid="], text=True, timeout=5)
        children = [int(pid) for pid, parent in map(str.split, rows.splitlines())
                    if int(parent) == process.pid]
        self.assertEqual(len(children), 1, children)
        return process, children[0]

    @staticmethod
    def stop_group(process):
        if process.poll() is None:
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
        process.wait(timeout=10)


if __name__ == "__main__":
    if len(sys.argv) < 2:
        sys.exit("Usage: python3 scripts/test-hach-dev.py /path/to/hach")
    HachDev.binary = str(Path(sys.argv.pop(1)).resolve(strict=True))
    unittest.main()
