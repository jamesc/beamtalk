# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for the `bt-ci` command line (BT-6054)."""

import io
import os
import subprocess
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

from ci_tool import cli, core

CI = Path(__file__).resolve().parents[2]


class Cli(unittest.TestCase):
    def test_every_subcommand_module_has_the_entry_points(self):
        for name, (module, summary) in cli.SUBCOMMANDS.items():
            self.assertTrue(callable(module.run), name)
            self.assertTrue(callable(module.add_arguments), name)
            self.assertTrue(summary, name)

    def test_unknown_subcommand_is_a_usage_error(self):
        with redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as cm:
            cli.main(["nope"])
        self.assertEqual(cm.exception.code, core.EXIT_USAGE)

    def test_a_subcommand_is_required(self):
        with redirect_stderr(io.StringIO()), self.assertRaises(SystemExit) as cm:
            cli.main([])
        self.assertEqual(cm.exception.code, core.EXIT_USAGE)

    def test_main_returns_the_subcommand_exit_code(self):
        with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()):
            self.assertEqual(cli.main(["cache-keys", str(core.REPO_ROOT)]), core.EXIT_OK)

    def test_output_is_utf_8_whatever_the_locale_says(self):
        code = "import sys; from ci_tool import cli, core; cli.SUBCOMMANDS = {'x': (type(sys)('x', 'x'), 'x')}; m = cli.SUBCOMMANDS['x'][0]; " \
               "m.add_arguments = lambda p: None; m.run = lambda a: core.out('日本 ✅') or 0; cli.main(['x'])"
        done = subprocess.run([sys.executable, "-c", code], cwd=CI, env={**os.environ, "PYTHONIOENCODING": "cp1252"}, capture_output=True, check=True)
        self.assertEqual(done.stdout.decode("utf-8").strip(), "日本 ✅")

    def test_every_subcommand_answers_help_with_exit_zero(self):
        for name in cli.SUBCOMMANDS:
            with self.subTest(name), redirect_stdout(io.StringIO()), self.assertRaises(SystemExit) as cm:
                cli.main([name, "--help"])
            self.assertEqual(cm.exception.code, core.EXIT_OK, name)

    def test_launcher_runs_from_any_directory_and_lists_subcommands(self):
        p = subprocess.run([sys.executable, str(CI / "bt-ci"), "--help"], cwd="/",
                           capture_output=True, text=True, check=False)
        self.assertEqual(p.returncode, 0, p.stderr)
        for name in cli.SUBCOMMANDS:
            self.assertIn(name, p.stdout)


if __name__ == "__main__":
    unittest.main()
