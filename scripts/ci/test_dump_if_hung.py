# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for dump_if_hung.py: a normal command passes through, a hung one is described and fails."""
import signal
import subprocess
import sys
import unittest
from pathlib import Path

SCRIPT = Path(__file__).with_name("dump_if_hung.py")
# The outer process waits for an inner one in a group of its own, which waits for input that never comes.
INNER = "import os; r, w = os.pipe(); print('waiting', flush=True); os.read(r, 1)"
HUNG = f"import subprocess, sys; subprocess.run([sys.executable, '-c', {INNER!r}], start_new_session=True)"


def run(seconds, *command):
    return subprocess.run([sys.executable, "-I", str(SCRIPT), seconds, *command], capture_output=True, text=True,
                          timeout=60)


@unittest.skipUnless(sys.platform == "linux", "reads /proc")
class DumpIfHung(unittest.TestCase):
    def test_a_command_that_ends_keeps_its_output_and_exit_code(self):
        done = run("60", sys.executable, "-c", "print('listing'); raise SystemExit(3)")
        self.assertEqual((done.returncode, done.stdout, done.stderr), (3, "listing\n", ""))

    def test_a_hung_command_is_described_with_its_children_and_fails(self):
        done = run("5", sys.executable, "-c", HUNG)
        self.assertEqual((done.returncode, done.stdout), (124, "waiting\n"))
        self.assertIn("still running after 5 s", done.stderr)
        self.assertEqual(done.stderr.count("\n=== "), 2, done.stderr)
        self.assertIn("pipe_read", done.stderr)
        # `run` returned, so nothing holds its pipes any more: the inner process was ended too.

    def test_a_stopped_script_leaves_nothing_behind(self):
        script = subprocess.Popen([sys.executable, "-I", str(SCRIPT), "60", sys.executable, "-c", HUNG],
                                  stdout=subprocess.PIPE, text=True)
        self.assertEqual(script.stdout.readline(), "waiting\n")
        script.send_signal(signal.SIGTERM)
        # Ends only when the inner process has closed the pipe too.
        self.assertEqual(script.communicate(timeout=30)[0], "")
        self.assertEqual(script.returncode, 128 + signal.SIGTERM)


if __name__ == "__main__":
    unittest.main()
