# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for just_recipes (BT-6048): the path-sensitive EUnit module convention."""

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
import tomllib
import unittest
from pathlib import Path
from unittest import mock

import just_recipes as j


class PathModules(unittest.TestCase):
    def write(self, root, name, text):
        d = Path(root) / "runtime" / "apps" / "app" / "test"
        d.mkdir(parents=True, exist_ok=True)
        (d / f"{name}.erl").write_text(text, encoding="utf-8")

    def scan(self, files):
        with tempfile.TemporaryDirectory() as root:
            for name, text in files.items():
                self.write(root, name, text)
            with mock.patch.object(j, "RUNTIME", Path(root) / "runtime"), \
                    mock.patch.object(j, "ROOT", Path(root)):
                return j.path_modules()

    def test_marked_true_is_selected(self):
        sel, unmarked = self.scan({"a_paths_tests": "-module(a).\n-beamtalk_path_sensitive(true).\n"})
        self.assertEqual((sel, unmarked), (["a_paths_tests"], []))

    def test_name_match_without_mark_is_reported(self):
        sel, unmarked = self.scan({"beamtalk_git_tests": "-module(x).\n"})
        self.assertEqual(sel, [])
        self.assertEqual(len(unmarked), 1)

    def test_false_opts_out(self):
        sel, unmarked = self.scan({"beamtalk_git_tests": "-beamtalk_path_sensitive(false).\n"})
        self.assertEqual((sel, unmarked), ([], []))

    def test_unrelated_name_needs_no_mark(self):
        self.assertEqual(self.scan({"beamtalk_list_tests": "-module(x).\n"}), ([], []))

    def test_name_heuristic(self):
        for name in ("beamtalk_source_path_tests", "beamtalk_repl_paths_tests", "beamtalk_git_tests",
                     "beamtalk_workspace_staging_tests", "beamtalk_workspace_file_tests"):
            self.assertTrue(j.NAME_RE.search(name), name)
        for name in ("beamtalk_digit_tests", "beamtalk_pathological_tests", "beamtalk_file_tests"):
            self.assertFalse(j.NAME_RE.search(name), name)


class RepoState(unittest.TestCase):
    def test_every_path_named_module_in_the_repo_is_marked(self):
        sel, unmarked = j.path_modules()
        self.assertEqual(unmarked, [])
        self.assertIn("beamtalk_repl_paths_tests", sel)


class RustDoctests(unittest.TestCase):
    """`_test-rust` runs the doctests only in shard 1 (nextest cannot partition them)."""

    def doc_runs(self, partition):
        calls = []
        args = j.argparse.Namespace(crate="", filterset="all()", skip_cargo_args="",
                                    partition=partition, lib_kinds="^lib$")
        with mock.patch.object(j, "have", return_value=True), \
                mock.patch.object(j, "run", return_value=0), \
                mock.patch.object(j, "cargo_summary", side_effect=lambda c: calls.append(c) or 0), \
                mock.patch.object(j, "out"):
            self.assertEqual(j.cmd_rust(args), 0)
        return sum("--doc" in c for c in calls)

    def test_only_shard_one_runs_the_doctests(self):
        self.assertEqual(self.doc_runs("slice:1/4"), 1)
        for n in (2, 3, 4):
            self.assertEqual(self.doc_runs(f"slice:{n}/4"), 0)

    def test_an_unpartitioned_run_runs_them(self):
        self.assertEqual(self.doc_runs(""), 1)


class EunitRun(unittest.TestCase):
    """The suite in one node: `test-runtime-one-node`."""

    def run_runtime(self, rc, env_extra=None, text="a\nb\nc\n"):
        seen = []

        def fake_capture(cmd, env=None, cwd=None):
            seen.append((cmd, env))
            return rc, text

        args = j.argparse.Namespace(epmd_port="4373", run_only=False, one_node=True, check_groups=False)
        patched = {k: v for k, v in (env_extra or {}).items()}
        with mock.patch.dict(j.os.environ, patched, clear=False), \
                mock.patch.object(j, "capture", side_effect=fake_capture), \
                mock.patch.object(j, "eunit_summary") as summary, \
                mock.patch.object(j, "out") as out:
            code = j.cmd_runtime(args)
        return code, seen, summary, [c.args[0] for c in out.call_args_list]

    def test_epmd_port_is_set_for_both_halves(self):
        with mock.patch.dict(j.os.environ, {}, clear=False):
            j.os.environ.pop("ERL_EPMD_PORT", None)
            code, seen, _, _ = self.run_runtime(0)
        self.assertEqual(code, 0)
        self.assertEqual([e["ERL_EPMD_PORT"] for _, e in seen], ["4373", "4373"])

    def test_an_epmd_port_already_set_wins(self):
        _, seen, _, _ = self.run_runtime(0, {"ERL_EPMD_PORT": "9999"})
        self.assertEqual([e["ERL_EPMD_PORT"] for _, e in seen], ["9999", "9999"])

    def test_success_prints_the_last_two_lines_of_each_half(self):
        _, _, _, lines = self.run_runtime(0)
        self.assertEqual(lines.count("b\nc"), 2)

    def test_failure_returns_rebar3s_exit_code_and_summarises(self):
        code, seen, summary, _ = self.run_runtime(5)
        self.assertEqual(code, 5)
        self.assertEqual(len(seen), 1)  # the stdlib half does not run
        summary.assert_called_once()

    def test_progress_env_streams_instead_of_buffering(self):
        proc = mock.MagicMock()
        proc.stdout = iter(["one\n", "two\n"])
        proc.wait.return_value = 0
        args = j.argparse.Namespace(epmd_port="4373", run_only=False)
        with mock.patch.dict(j.os.environ, {"BEAMTALK_EUNIT_PROGRESS": "1"}), \
                mock.patch.object(j.subprocess, "Popen", return_value=proc) as popen, \
                mock.patch.object(j, "capture") as cap, \
                mock.patch.object(j, "out") as out:
            proc.stdout = iter(["one\n", "two\n"])
            self.assertEqual(j.eunit("x", [], dict(j.os.environ)), 0)
        popen.assert_called_once()
        cap.assert_not_called()
        self.assertEqual([c.args[0] for c in out.call_args_list], ["one", "two"])


class EunitNodeGroups(unittest.TestCase):
    """`test-runtime`: node groups, on every platform (BT-6084)."""

    def run_runtime(self, rc=0, windows=False, one_node=False, check_groups=False, env=None):
        """Returns (exit code, the commands with their environments, the reports copied out)."""
        seen = []
        with tempfile.TemporaryDirectory() as tmp:
            groups = Path(tmp, "_build/isolation")
            (groups / "group_7").mkdir(parents=True)
            (groups / "group_7/TEST-stale.xml").write_text("")
            (groups / "groups-summary.md").write_text("the previous run")
            surefire = Path(tmp, "surefire")
            surefire.mkdir()

            def fake(cmd, env=None, cwd=None):
                seen.append((cmd, env))
                if "groups" in cmd:
                    if check_groups:  # a name that upload-artifact takes
                        self.assertEqual(
                            [p.name for p in Path(cmd[-1]).iterdir()], ["TEST-directory__a_test.xml"])
                    self.assertFalse((groups / "groups-summary.md").exists())
                    (groups / "group_0").mkdir()
                    (groups / "group_0/TEST-a_tests.xml").write_text("")
                elif check_groups:  # rebar3's name for the report of `--dir`
                    Path(env["BEAMTALK_EUNIT_SUREFIRE_DIR"], "TEST-directory_:a:test.xml").write_text("")
                return rc, "a\nb\nc\nd\n"

            args = j.argparse.Namespace(epmd_port="4373", run_only=False, one_node=one_node, check_groups=check_groups)
            environ = {"BEAMTALK_EUNIT_SUREFIRE_DIR": str(surefire), "GITHUB_ACTIONS": "", **(env or {})}
            with mock.patch.dict(j.os.environ, environ), mock.patch.object(j, "RUNTIME", Path(tmp)), \
                    mock.patch.object(j, "IS_WINDOWS", windows), mock.patch.object(j, "eunit_summary"), \
                    mock.patch.object(j, "capture", side_effect=fake), \
                    mock.patch.object(j, "run", side_effect=lambda *a, **k: fake(*a, **k)[0]), \
                    mock.patch.object(j, "out"):
                code = j.cmd_runtime(args)
            return code, seen, sorted(p.name for p in surefire.iterdir())

    def programs(self, seen):
        return [cmd[0] for cmd, _ in seen]

    def test_the_groups_run_and_their_reports_go_where_rebar3s_would(self):
        for actions in ("", "true"):
            code, seen, reports = self.run_runtime(env={"GITHUB_ACTIONS": actions})
            self.assertEqual((code, self.programs(seen)), (0, ["escript"]))
            self.assertEqual(reports, ["TEST-a_tests.xml"])  # not the stale group's
            self.assertNotIn("BEAMTALK_EUNIT_SUREFIRE_DIR", seen[0][1])
            self.assertEqual(seen[0][1]["ERL_EPMD_PORT"], "4373")

    def test_a_failure_is_the_exit_code(self):
        self.assertEqual(self.run_runtime(rc=1)[0], 1)

    def test_one_node_runs_rebar3_twice(self):
        _, seen, _ = self.run_runtime(one_node=True)
        self.assertEqual([Path(p).stem for p in self.programs(seen)], ["rebar3", "rebar3"])

    def test_windows_runs_the_groups_too(self):
        # In one node the suite was half of the nightly's Windows job, which reached its limit.
        _, seen, _ = self.run_runtime(windows=True)
        self.assertEqual(self.programs(seen), ["escript"])

    def test_check_groups_runs_both_and_fails_with_either(self):
        code, seen, _ = self.run_runtime(one_node=True, check_groups=True)
        self.assertEqual((code, len(seen)), (0, 3))
        reference = seen[0][1]["BEAMTALK_EUNIT_SUREFIRE_DIR"]
        self.assertEqual(seen[2][0][-2:], ["--check-cases", reference])
        code, seen, _ = self.run_runtime(rc=1, one_node=True, check_groups=True)
        self.assertEqual((code, len(seen)), (1, 3))  # both halves run: the case check needs every report

    def test_a_failed_half_stops_a_plain_one_node_run(self):
        code, seen, _ = self.run_runtime(rc=1, one_node=True)
        self.assertEqual((code, len(seen)), (1, 1))


class ProgressSwitch(unittest.TestCase):
    """BEAMTALK_EUNIT_PROGRESS is off when unset, empty or 0, like rebar.config.script."""

    def streams(self, value):
        env = {} if value is None else {"BEAMTALK_EUNIT_PROGRESS": value}
        proc = mock.MagicMock()
        proc.stdout = iter([])
        proc.wait.return_value = 0
        with mock.patch.object(j.subprocess, "Popen", return_value=proc) as popen, \
                mock.patch.object(j, "capture", return_value=(0, "x")), \
                mock.patch.object(j, "out"):
            j.eunit("x", [], env)
        return popen.called

    def test_off_values_buffer(self):
        for v in (None, "", "0"):
            self.assertFalse(self.streams(v), v)

    def test_other_values_stream(self):
        self.assertTrue(self.streams("1"))


class UnixOnly(unittest.TestCase):
    def run_cmd(self, windows, command):
        args = j.argparse.Namespace(name="lint-x", message="", command=command)
        calls = []
        with mock.patch.object(j, "IS_WINDOWS", windows), \
                mock.patch.object(j, "run", side_effect=lambda c: calls.append(c) or (3 if c == ["bad"] else 0)), \
                mock.patch.object(j, "out") as out:
            rc = j.cmd_unix_only(args)
        return rc, calls, [c.args[0] for c in out.call_args_list]

    def test_windows_prints_the_skip_message_and_runs_nothing(self):
        self.assertEqual(self.run_cmd(True, ["bash", "x.sh"]),
                         (0, [], ["lint-x: skipped on Windows (covered by Linux CI)"]))

    def test_unix_runs_each_command_in_order(self):
        rc, calls, _ = self.run_cmd(False, ["bash", "x.sh", "--self-test", "--and", "bash", "x.sh"])
        self.assertEqual((rc, calls), (0, [["bash", "x.sh", "--self-test"], ["bash", "x.sh"]]))

    def test_unix_stops_at_the_first_failure(self):
        rc, calls, _ = self.run_cmd(False, ["bad", "--and", "bash", "never"])
        self.assertEqual((rc, calls), (3, [["bad"]]))


class StampAndGitBash(unittest.TestCase):
    def test_stamp_writes_on_unix_only(self):
        args = j.argparse.Namespace(lang="rust")
        with mock.patch.object(j, "IS_WINDOWS", False), mock.patch.object(j, "run", return_value=0) as run:
            self.assertEqual(j.cmd_stamp(args), 0)
        self.assertEqual(run.call_args.args[0][1:], ["write", "rust"])
        with mock.patch.object(j, "IS_WINDOWS", True), mock.patch.object(j, "run") as run:
            self.assertEqual(j.cmd_stamp(args), 0)
        run.assert_not_called()

    def git_bash(self, windows, found):
        args = j.argparse.Namespace(name="t", script="s.sh", script_args=["a"])
        with mock.patch.object(j, "IS_WINDOWS", windows), \
                mock.patch.object(j, "windows_git_bash", return_value=found), \
                mock.patch.object(j, "run", return_value=0) as run, \
                mock.patch.object(j, "out") as out:
            rc = j.cmd_git_bash(args)
        return rc, run.call_args.args[0] if run.called else None, [c.args[0] for c in out.call_args_list]

    def test_unix_uses_bash(self):
        self.assertEqual(self.git_bash(False, None), (0, ["bash", "s.sh", "a"], []))

    def test_windows_uses_the_git_bash_found(self):
        self.assertEqual(self.git_bash(True, "C:/Git/bin/bash.exe")[1], ["C:/Git/bin/bash.exe", "s.sh", "a"])

    def test_windows_without_git_bash_fails_with_a_message(self):
        rc, cmd, lines = self.git_bash(True, None)
        self.assertEqual((rc, cmd), (1, None))
        self.assertIn("Git Bash not found", lines[0])

    def test_linux_only_runs_on_linux_and_names_the_ci_job_elsewhere(self):
        args = j.argparse.Namespace(name="test-x", job="lint", why="it needs flock", command=["bash", "x.sh"])
        for platform, ran in (("linux", True), ("darwin", False), ("win32", False)):
            with self.subTest(platform), mock.patch.object(j.sys, "platform", platform), \
                    mock.patch.object(j, "run", return_value=3) as run, mock.patch.object(j, "out") as out:
                self.assertEqual(j.cmd_linux_only(args), 3 if ran else 0)
                self.assertEqual(run.called, ran)
                self.assertEqual([c.args[0] for c in out.call_args_list], [] if ran else [
                    "⏭️  test-x: left out here, it needs flock. CI's `lint` job runs it on Linux."])

    def test_unix_only_message_can_be_overridden(self):
        args = j.argparse.Namespace(name="n", message="custom", command=["x"])
        with mock.patch.object(j, "IS_WINDOWS", True), mock.patch.object(j, "out") as out:
            j.cmd_unix_only(args)
        out.assert_called_once_with("custom")


class BuildAndClean(unittest.TestCase):
    def test_rm_rf_removes_trees_files_and_missing_paths(self):
        import tempfile
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            (root / "a/b").mkdir(parents=True)
            (root / "a/b/f").write_text("x")
            (root / "a/b/ro").write_text("x")
            (root / "a/b/ro").chmod(0o444)
            (root / "file").write_text("x")
            for name in ("a", "file", "missing"):
                j.rm_rf(root / name, strict=True)
            self.assertEqual(list(root.iterdir()), [])

    def test_rm_rf_strict_reports_and_lax_ignores(self):
        import tempfile
        with tempfile.TemporaryDirectory() as d:
            f = Path(d) / "f"
            f.write_text("x")
            with mock.patch.object(Path, "unlink", side_effect=PermissionError("no")), \
                    mock.patch.object(j, "out"):
                j.rm_rf(f, strict=False)
                with self.assertRaises(SystemExit):
                    j.rm_rf(f, strict=True)

    def test_clean_and_purge_fail_naming_the_path_on_unix(self):
        import tempfile
        with tempfile.TemporaryDirectory() as d, mock.patch.object(j, "IS_WINDOWS", False):
            root = Path(d)
            stuck = root / "stuck"
            stuck.write_text("x")
            cache = root / ".cargo/registry/cache"
            cache.mkdir(parents=True)
            with mock.patch.object(j, "ROOT", root), mock.patch.object(Path, "home", return_value=root), \
                    mock.patch.object(Path, "unlink", side_effect=PermissionError("denied")), \
                    mock.patch.object(Path, "is_dir", return_value=False), \
                    mock.patch("builtins.input", return_value=""):
                with mock.patch.object(j, "out") as out, self.assertRaises(SystemExit) as cm:
                    j.cmd_rm_rf(j.argparse.Namespace(paths=["stuck"]))
                self.assertEqual(cm.exception.code, 1)
                self.assertIn(str(stuck), out.call_args[0][0])
                with mock.patch.object(j, "out") as out, self.assertRaises(SystemExit) as cm:
                    j.cmd_purge_cargo_cache(None)
                self.assertEqual(cm.exception.code, 1)
                self.assertIn(str(cache), out.call_args[0][0])

    def test_cargo_cache_purge_asks_first_and_deletes(self):
        import tempfile
        with tempfile.TemporaryDirectory() as d:
            cache = Path(d) / ".cargo/registry/cache"
            cache.mkdir(parents=True)
            with mock.patch.object(Path, "home", return_value=Path(d)), mock.patch.object(j, "out"), \
                    mock.patch("builtins.input", return_value=""):
                self.assertEqual(j.cmd_purge_cargo_cache(None), 0)
            self.assertFalse(cache.exists())
            cache.mkdir(parents=True)
            with mock.patch.object(Path, "home", return_value=Path(d)), mock.patch.object(j, "out"), \
                    mock.patch("builtins.input", side_effect=EOFError):
                self.assertEqual(j.cmd_purge_cargo_cache(None), 1)
            self.assertTrue(cache.exists())

    def test_erlang_compile_takes_the_lock_on_linux_only(self):
        for platform, expected in (("linux", ["flock", ".rebar3-compile.lock", "rebar3", "compile"]),
                                   ("darwin", ["rebar3", "compile"]), ("win32", ["rebar3", "compile"])):
            with mock.patch.object(j.sys, "platform", platform), \
                    mock.patch.object(j, "run", return_value=0) as run:
                j.cmd_erlang_compile(None)
            self.assertEqual(run.call_args.args[0], expected, platform)

    def test_hex_bridge_is_a_noop_outside_a_cloud_container(self):
        with mock.patch.dict(j.os.environ, {"CLAUDE_CODE_REMOTE": "false"}), \
                mock.patch.object(j.subprocess, "Popen") as popen:
            self.assertEqual(j.cmd_hex_bridge(None), 0)
        popen.assert_not_called()

    def test_hex_bridge_leaves_a_live_proxy_alone(self):
        with mock.patch.dict(j.os.environ, {"CLAUDE_CODE_REMOTE": "true"}), \
                mock.patch.object(j, "IS_WINDOWS", False), \
                mock.patch.object(j, "port_open", return_value=True), \
                mock.patch.object(j.subprocess, "Popen") as popen:
            self.assertEqual(j.cmd_hex_bridge(None), 0)
        popen.assert_not_called()

    def test_hex_bridge_starts_a_dead_proxy_detached_and_still_exits_zero(self):
        with mock.patch.dict(j.os.environ, {"CLAUDE_CODE_REMOTE": "true"}), \
                mock.patch.object(j, "IS_WINDOWS", False), \
                mock.patch.object(j, "port_open", return_value=False), \
                mock.patch.object(j.time, "sleep"), mock.patch.object(j, "out"), \
                mock.patch.object(j.subprocess, "Popen") as popen:
            self.assertEqual(j.cmd_hex_bridge(None), 0)
        self.assertTrue(popen.call_args.kwargs["start_new_session"])

    def test_human_size(self):
        self.assertEqual([j.human_size(n) for n in (500, 2048, 5 * 1024 * 1024)], ["500B", "2.0K", "5.0M"])

    def test_build_vscode_needs_npm_and_the_lsp_binary(self):
        with mock.patch.object(j, "have", return_value=False), mock.patch.object(j, "out"):
            self.assertEqual(j.cmd_build_vscode(None), 1)
        with mock.patch.object(j, "have", return_value=True), mock.patch.object(j, "out") as out, \
                mock.patch.object(j, "ROOT", Path("/nonexistent")):
            self.assertEqual(j.cmd_build_vscode(None), 1)
        self.assertIn("   Build first: just build-lsp", [c.args[0] for c in out.call_args_list])

    def test_build_vscode_installs_from_the_lockfile_on_every_platform(self):
        import tempfile
        for windows, verb in ((False, "ci"), (True, "ci")):
            with tempfile.TemporaryDirectory() as d:
                root = Path(d)
                name = "beamtalk-lsp.exe" if windows else "beamtalk-lsp"
                (root / "target/debug").mkdir(parents=True)
                (root / "target/debug" / name).write_bytes(b"x" * 10)
                (root / "editors/vscode").mkdir(parents=True)
                with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "IS_WINDOWS", windows), \
                        mock.patch.object(j, "have", return_value=True), mock.patch.object(j, "out"), \
                        mock.patch.object(j, "run", return_value=0) as run:
                    self.assertEqual(j.cmd_build_vscode(None), 0)
                self.assertEqual(run.call_args_list[0].args[0], ["npm", verb, "--quiet"])
                self.assertEqual(run.call_args_list[1].args[0], ["npm", "run", "compile"])
                self.assertTrue((root / "editors/vscode/bin" / name).is_file())


class DistRecipes(unittest.TestCase):
    def tree(self, root, windows=False):
        exe = ".exe" if windows else ""
        (root / "target/release").mkdir(parents=True)
        for name in j.RELEASE_BINARIES:
            (root / "target/release" / (name + exe)).write_bytes(b"bin")
        (root / "runtime/apps/beamtalk_runtime/include").mkdir(parents=True)
        (root / "runtime/apps/beamtalk_runtime/include/beamtalk.hrl").write_text("-define(X, 1).")
        (root / "runtime/tools").mkdir(parents=True)
        (root / "runtime/tools/rebar3").write_text("#!escript")

    def install(self, root, windows, prefix, scripts_rc=0):
        calls = []
        with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "IS_WINDOWS", windows), \
                mock.patch.object(j, "windows_git_bash", return_value="C:/Git/bin/bash.exe"), \
                mock.patch.object(j, "run", side_effect=lambda c, **k: calls.append(c) or scripts_rc), \
                mock.patch.object(j, "out") as out:
            rc = j.install_layout(prefix)
        return rc, calls, [c.args[0] for c in out.call_args_list]

    def test_install_layout_copies_binaries_headers_and_rebar3(self):
        for windows in (False, True):
            with tempfile.TemporaryDirectory() as d:
                root = Path(d)
                self.tree(root, windows)
                prefix = root / "out"
                rc, calls, _ = self.install(root, windows, prefix)
                exe = ".exe" if windows else ""
                self.assertEqual(rc, 0)
                for name in j.RELEASE_BINARIES:
                    self.assertTrue((prefix / "bin" / (name + exe)).is_file(), name)
                self.assertTrue((prefix / "lib/beamtalk/lib/beamtalk_runtime/include/beamtalk.hrl").is_file())
                self.assertTrue((prefix / "lib/beamtalk/tools/rebar3").is_file())
                # the two shared bash scripts, Git Bash on Windows
                scripts = [next(a for a in c if a.endswith(".sh")).split("/")[-1] for c in calls]
                self.assertEqual(scripts, ["install-otp-apps.sh", "install-share.sh"])
                self.assertEqual(calls[0][0] == "C:/Git/bin/bash.exe", windows)

    def test_install_layout_lists_its_modules_and_drops_an_older_builds(self):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            self.tree(root)
            prefix = root / "out"
            lib = prefix / "lib/beamtalk/lib"
            stale = lib / "beamtalk_stdlib/ebin/moved.beam"
            stale.parent.mkdir(parents=True)
            stale.write_bytes(b"old")

            def copy_apps(cmd, **_):
                if any(str(a).endswith("install-otp-apps.sh") for a in cmd):
                    for name in ("beamtalk_runtime/ebin/moved.beam", "beamtalk_stdlib/ebin/bt@set.beam"):
                        (lib / name).parent.mkdir(parents=True, exist_ok=True)
                        (lib / name).write_bytes(b"new")
                    (lib / "beamtalk_runtime/ebin/beamtalk_runtime.app").write_text('{vsn, "1.2.3-dev+abc"}')
                return 0

            with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "IS_WINDOWS", False), \
                    mock.patch.object(j, "run", side_effect=copy_apps), mock.patch.object(j, "out"):
                self.assertEqual(j.install_layout(prefix), 0)
            self.assertFalse(stale.exists())
            self.assertEqual(
                (prefix / "lib/beamtalk/modules.txt").read_bytes(),
                b"version 1.2.3-dev+abc\nmodules 2\n"
                b"beamtalk_runtime/ebin/moved.beam\nbeamtalk_stdlib/ebin/bt@set.beam\n")

    def test_check_dist_versions_names_each_app_with_another_version(self):
        def check(version, vsns):
            with tempfile.TemporaryDirectory() as d:
                for app, vsn in vsns.items():
                    ebin = Path(d) / "dist/lib/beamtalk/lib" / app / "ebin"
                    ebin.mkdir(parents=True)
                    (ebin / f"{app}.app").write_text(
                        "{application,%s,\n  [{description,\"x\"},\n   {vsn,\"%s\"}]}.\n" % (app, vsn))
                ran = mock.Mock(stdout=version)
                with mock.patch.object(j, "ROOT", Path(d)), mock.patch.object(j, "out") as out, \
                        mock.patch.object(j.subprocess, "run", return_value=ran):
                    rc = j.cmd_check_dist_versions(None)
            return rc, [c.args[0] for c in out.call_args_list]

        good = {"beamtalk_runtime": "0.11.0-dev+3e8e2a0", "beamtalk_stdlib": "0.11.0-dev+3e8e2a0", "ranch": "2.2.0"}
        said = "beamtalk 0.11.0-dev+3e8e2a0 (2026-12-25)\n"
        self.assertEqual(check(said, good)[0], 0)
        self.assertEqual(check(said.replace(" (", ".dirty ("), good)[0], 0)
        for cut in ("", "0.11.0-dev+3e8"):
            rc, lines = check(said, {**good, "beamtalk_stdlib": cut})
            self.assertEqual((rc, len(lines)), (1, 1))
            self.assertIn(f"beamtalk_stdlib was built with version {cut!r}", lines[0])
        # Nothing to compare is not a pass.
        self.assertEqual(check(said, {"ranch": "2.2.0"})[0], 1)
        self.assertEqual(check("", good)[0], 1)

    def test_install_layout_names_the_missing_binary(self):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            self.tree(root)
            (root / "target/release/beamtalk-mcp").unlink()
            rc, calls, lines = self.install(root, False, root / "out")
        self.assertEqual((rc, calls), (1, []))
        self.assertEqual(lines, ["❌ beamtalk-mcp not found. Run 'just build-release' first."])

    def test_install_layout_needs_headers_and_rebar3(self):
        for missing, text in (("runtime/apps/beamtalk_runtime/include/beamtalk.hrl", "No .hrl headers"),
                              ("runtime/tools/rebar3", "Bundled rebar3 not found")):
            with tempfile.TemporaryDirectory() as d:
                root = Path(d)
                self.tree(root)
                (root / missing).unlink()
                rc, _, lines = self.install(root, False, root / "out")
            self.assertEqual(rc, 1)
            self.assertIn(text, lines[-1])

    def test_a_failing_script_stops_the_install_with_its_exit_code(self):
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            self.tree(root)
            rc, calls, lines = self.install(root, False, root / "out", scripts_rc=4)
        self.assertEqual((rc, len(calls)), (4, 1))
        self.assertIn("Installing OTP apps", lines[-1])

    def test_install_file_replaces_atomically_and_sets_the_mode(self):
        with tempfile.TemporaryDirectory() as d:
            src, dst = Path(d) / "s", Path(d) / "d"
            src.write_text("new")
            dst.write_text("old")
            j.install_file(src, dst, 0o755)
            self.assertEqual((dst.read_text(), dst.stat().st_mode & 0o777), ("new", 0o755))
            self.assertEqual(sorted(p.name for p in Path(d).iterdir()), ["d", "s"])

    def run_dist_desktop(self, windows, launcher_exists=True, tauri=True):
        calls = []
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)
            (root / "VERSION").write_text("1.2.3\n")
            if launcher_exists:
                name = "bt_attach.bat" if windows else "server"
                (root / "dist-liveview/bin").mkdir(parents=True)
                (root / "dist-liveview/bin" / name).write_text("x")
                (root / "dist-liveview/bin" / name).chmod(0o755)
            with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "IS_WINDOWS", windows), \
                    mock.patch.object(j, "have", return_value=tauri), mock.patch.object(j, "out") as out, \
                    mock.patch.object(j, "run", side_effect=lambda c, **k: calls.append(c) or 0):
                rc = j.cmd_dist_desktop_platform(j.argparse.Namespace(bundles="msi,nsis"))
            lines = [c.args[0] for c in out.call_args_list]
            cfg = calls[0][-1] if calls else None
            cfg_text = Path(cfg).read_text() if windows and cfg and Path(cfg).exists() else None
        return rc, calls, lines, cfg_text

    def test_dist_desktop_platform_passes_the_version_inline_on_unix(self):
        rc, calls, lines, _ = self.run_dist_desktop(False)
        self.assertEqual(rc, 0)
        self.assertEqual(calls[0], ["cargo", "tauri", "build", "--bundles", "msi,nsis",
                                    "--config", '{"version":"1.2.3"}'])
        self.assertEqual(lines[0], "📦 Building desktop app v1.2.3 (msi,nsis)...")

    def test_dist_desktop_platform_passes_a_config_file_on_windows(self):
        rc, calls, _, _ = self.run_dist_desktop(True)
        self.assertEqual(rc, 0)
        self.assertEqual(calls[0][:6], ["cargo", "tauri", "build", "--bundles", "msi,nsis", "--config"])
        self.assertTrue(calls[0][6].endswith(".json"))
        self.assertFalse(Path(calls[0][6]).exists())  # cleaned up afterwards

    def test_dist_desktop_platform_needs_the_liveview_launcher_and_tauri(self):
        rc, calls, lines, _ = self.run_dist_desktop(False, launcher_exists=False)
        self.assertEqual((rc, calls), (1, []))
        self.assertIn("dist-liveview/bin/server not found", lines[0])
        rc, _, lines, _ = self.run_dist_desktop(True, launcher_exists=False)
        self.assertIn("bt_attach.bat not found", lines[0])
        rc, calls, lines, _ = self.run_dist_desktop(False, tauri=False)
        self.assertEqual((rc, calls), (1, []))
        self.assertIn("cargo-tauri not found", lines[0])

    def test_dist_liveview_sets_the_utf8_flag_on_unix_only(self):
        for windows in (False, True):
            envs = []
            with tempfile.TemporaryDirectory() as d, \
                    mock.patch.object(j, "ROOT", Path(d)), mock.patch.object(j, "IS_WINDOWS", windows), \
                    mock.patch.dict(j.os.environ, {}, clear=False), mock.patch.object(j, "out"), \
                    mock.patch.object(j, "run", side_effect=lambda c, cwd=None, env=None: envs.append((c, env)) or 0):
                j.os.environ.pop("ELIXIR_ERL_OPTIONS", None)
                self.assertEqual(j.cmd_dist_liveview(None), 0)
            self.assertEqual([c[0][1] for c in envs],
                             ["deps.get", "assets.setup", "assets.deploy", "release", "phx.digest.clean"])
            self.assertTrue(all(e["MIX_ENV"] == "prod" for _, e in envs))
            self.assertEqual("ELIXIR_ERL_OPTIONS" in envs[0][1], not windows)

    def agent_checkout(self, d, vsn="1.2.3-dev+abc"):
        """A checkout with a build and the fetched `agents` source, and a `run` that builds both."""
        root = Path(d)
        for path in ("target/debug", "editors/liveview/deps/beamtalk_agents/src"):
            (root / path).mkdir(parents=True)
        (root / "VERSION").write_text("1.2.3\n")
        (root / f"target/debug/beamtalk{j.EXE}").write_text("")
        for name in ("beamtalk.toml", "LICENSE", "src/a.bt"):
            (root / "editors/liveview/deps/beamtalk_agents" / name).write_text("x")

        def app(ebin, name):
            ebin.mkdir(parents=True)
            (ebin / f"{name}.app").write_text(f'{{application, {name}, [{{vsn, "{vsn}"}}]}}.')
            (ebin / f"{name}.core").write_text("x")

        def run(cmd, cwd=None, env=None):
            if cmd[1:] == ["build"]:
                self.assertTrue((Path(cwd) / "src/a.bt").is_file())
                app(Path(cwd) / "_build/dev/ebin", "agents")
            elif "install-otp-apps" in " ".join(cmd):
                for name in ("beamtalk_runtime", "beamtalk_stdlib", "beamtalk_compiler"):
                    app(Path(cmd[-1]) / name / "ebin", name)
            return 0
        return root, run

    def test_agent_files_hold_the_runtime_the_stdlib_and_the_agents(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(j, "ROOT", Path(d)), mock.patch.object(j, "out"):
            root, run = self.agent_checkout(d)
            with mock.patch.object(j, "run", side_effect=run):
                self.assertEqual(j.cmd_liveview_agent_files(None), 0)
            target = root / j.AGENT_FILES
            self.assertEqual(sorted(p.name for p in target.iterdir()), sorted(j.AGENT_APPS))
            self.assertFalse((target / "agents/ebin/agents.core").exists())
            self.assertTrue((target / "agents/LICENSE").is_file())
            # Made elsewhere, as in the release jobs: copied as it is, and complete or refused.
            given = root / "given"
            target.rename(given)
            with mock.patch.dict(j.os.environ, {"BEAMTALK_AGENT_FILES": str(given)}):
                self.assertEqual(j.provide_agent_files(), 0)
                self.assertEqual(j.agent_files_missing(target), [])
                (root / "VERSION").write_text("1.3.0")
                self.assertEqual(j.provide_agent_files(), 1)
                (root / "VERSION").write_text("1.2.3")
                self.assertEqual(j.provide_agent_files(), 0)
                (given / "agents/ebin/agents.app").unlink()
                self.assertEqual(j.provide_agent_files(), 1)

    def test_agent_files_of_another_version_are_refused(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(j, "ROOT", Path(d)), \
                mock.patch.object(j, "out") as out:
            root, run = self.agent_checkout(d, vsn="1.2.2")
            with mock.patch.object(j, "run", side_effect=run):
                self.assertEqual(j.cmd_liveview_agent_files(None), 1)
            self.assertIn("it is 1.2.2, not 1.2.3", out.call_args.args[0])
            self.assertFalse((root / j.AGENT_FILES).exists())

    def test_dist_liveview_without_a_build_has_no_agent_files(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(j, "ROOT", Path(d)), \
                mock.patch.object(j, "out") as out, mock.patch.dict(j.os.environ, {}, clear=False):
            j.os.environ.pop("BEAMTALK_AGENT_FILES", None)
            (Path(d) / j.AGENT_FILES).mkdir(parents=True)
            self.assertEqual(j.provide_agent_files(), 0)
            self.assertFalse((Path(d) / j.AGENT_FILES).exists())
            self.assertIn("can't run the coding agent", out.call_args.args[0])

    def test_dist_vscode_platform_builds_the_vsix(self):
        calls = []
        with mock.patch.object(j, "have", return_value=True), mock.patch.object(j, "out") as out, \
                mock.patch.object(j, "run", side_effect=lambda c, **k: calls.append(c) or 0):
            rc = j.cmd_dist_vscode_platform(j.argparse.Namespace(target="linux-x64"))
        self.assertEqual(rc, 0)
        self.assertEqual(calls, [["npm", "ci", "--quiet"],
                                 ["npx", "--no-install", "vsce", "package", "--target", "linux-x64",
                                  "--out", "../../beamtalk-linux-x64.vsix"]])
        self.assertEqual(out.call_args.args[0], "✅ VS Code extension: beamtalk-linux-x64.vsix")

    def test_test_desktop_runs_clippy_tests_and_the_node_tests_in_order(self):
        calls = []
        with tempfile.TemporaryDirectory() as d, mock.patch.object(j, "ROOT", Path(d)), \
                mock.patch.object(j, "run", side_effect=lambda c, cwd=None, env=None: calls.append((c[:2], cwd)) or 0):
            self.assertEqual(j.cmd_test_desktop(None), 0)
            self.assertTrue((Path(d) / "dist-liveview").is_dir())
        self.assertEqual([c for c, _ in calls], [["cargo", "clippy"], ["cargo", "test"], ["node", "--test"]])


class Resolve(unittest.TestCase):
    def test_program_resolved_through_which(self):
        with mock.patch.object(j.shutil, "which", return_value="C:/x/rebar3.CMD"):
            self.assertEqual(j.resolve(["rebar3", "eunit"]), ["C:/x/rebar3.CMD", "eunit"])

    def test_unfound_program_is_left_as_written(self):
        with mock.patch.object(j.shutil, "which", return_value=None):
            self.assertEqual(j.resolve(["nope", "a"]), ["nope", "a"])


class Summary(unittest.TestCase):
    def test_summary_lines_match(self):
        for line in ("test result: ok. 3 passed", "test x ... FAILED", "error[E0061]: x"):
            self.assertTrue(j.CARGO_SUMMARY.search(line), line)
        self.assertFalse(j.CARGO_SUMMARY.search("   Compiling foo"))


class KeepNextestReports(unittest.TestCase):
    """The JUnit report of a run from the nextest archive outlives the private extraction (BT-6090)."""

    def test_report_is_copied_into_the_checkouts_target(self):
        with tempfile.TemporaryDirectory() as root:
            root = Path(root)
            private = root / "target" / "nextest-x" / "target"
            (private / "nextest" / "platform").mkdir(parents=True)
            (private / "nextest" / "platform" / "junit.xml").write_text("<testsuites/>", encoding="utf-8")
            (private / "nextest" / "default").mkdir()
            with mock.patch.object(j, "ROOT", root):
                j.keep_nextest_reports(["--target-dir-remap", str(private), "--workspace-remap", str(root)])
            self.assertEqual((root / "target/nextest/platform/junit.xml").read_text(encoding="utf-8"), "<testsuites/>")
            self.assertFalse((root / "target/nextest/default").exists())

    def test_no_reports_is_not_an_error(self):
        with tempfile.TemporaryDirectory() as root:
            with mock.patch.object(j, "ROOT", Path(root)):
                j.keep_nextest_reports(["--target-dir-remap", str(Path(root) / "gone")])


@unittest.skipIf(sys.platform == "win32", "a bash script")
class SlowSuites(unittest.TestCase):
    """`just slow-suites` goes by the gates of ci-table.toml and corpus-gate.sh."""

    def names(self, *paths):
        script = Path(__file__).resolve().parent / "slow-suites.sh"
        run = subprocess.run([str(script)], input="\n".join(paths), text=True, capture_output=True, check=True)
        return [line.removeprefix("just ") for line in run.stdout.splitlines()]

    def test_each_gate(self):
        self.assertEqual(self.names("docs/a.md"), [])
        self.assertEqual(self.names("stdlib/src/integer.bt"), ["test-corpus"])
        self.assertEqual(self.names("runtime/apps/beamtalk_runtime/src/a.erl"), ["test-cluster", "test-install"])
        self.assertEqual(self.names("crates/beamtalk-lsp/src/a.rs"), ["test-cli-slow", "check-release-build"])
        self.assertEqual(
            self.names("docs/a.md", "Justfile"),
            ["test-corpus", "test-cli-slow", "check-release-build", "test-install"])

    def test_a_gate_that_fails_names_its_suites(self):
        script = Path(__file__).resolve().parent / "slow-suites.sh"
        with tempfile.TemporaryDirectory() as root:
            ci = Path(root) / "scripts/ci"
            ci.mkdir(parents=True)
            shutil.copy(script, ci)
            gate = ci / "corpus-gate.sh"
            for status, first in ((2, "just test-corpus"), (1, "just test-cli-slow")):
                gate.write_text(f"#!/bin/sh\nexit {status}\n")
                gate.chmod(0o755)
                # There is no bt-ci here, so the other gates can't be read either.
                run = subprocess.run([str(ci / script.name)], input="docs/a.md", text=True, capture_output=True, check=True)
                self.assertEqual(run.stdout.splitlines()[0], first)
                self.assertIn("just test-install", run.stdout)

if __name__ == "__main__":
    unittest.main()


class JustfileBuildSources(unittest.TestCase):
    """BT-6937: a recipe that rebuilds or tests the tree leaves no part of it at an older commit.

    The client and the workspace node each carry the commit they were built from, and the
    node refuses a different one. So whatever rebuilds one must rebuild the other.
    """

    @classmethod
    def setUpClass(cls):
        dump = subprocess.run(["just", "--dump", "--dump-format", "json"], cwd=j.ROOT, check=True,
                              stdout=subprocess.PIPE, encoding="utf-8").stdout
        cls.recipes = json.loads(dump)["recipes"]

    def reaches(self, name):
        seen, todo = set(), [name]
        while todo:
            for dep in self.recipes[todo.pop()]["dependencies"]:
                if dep["recipe"] not in seen:
                    seen.add(dep["recipe"])
                    todo.append(dep["recipe"])
        return seen

    def test_every_rust_build_refreshes_the_plain_copy(self):
        # `run-test-bunit` and friends run target/plain/debug/beamtalk, never target/debug.
        for name in ("build-rust", "build", "build-stdlib", "coverage-build"):
            self.assertIn("build-bins", self.reaches(name), name)

    def test_a_plain_recipe_of_a_beamtalk_suite_builds_what_it_runs(self):
        for run_only in sorted(j.PLAIN_RECIPES):
            deps = self.reaches(run_only.removeprefix("run-"))
            self.assertLessEqual({"build-bins", "build-erlang"}, deps, run_only)

    def test_a_plain_recipe_whose_tests_start_a_node_builds_the_runtime(self):
        for name in ("test-rust", "test-rust-crate", "test-rust-shard", "test-rust-platform",
                     "test-rust-platform-shard", "test-cli-slow", "test-repl-protocol",
                     "test-parity", "test-integration", "test-mcp", "test-runtime", "test-one"):
            self.assertIn("build-erlang", self.reaches(name), name)

    def test_the_stdlib_lint_builds_the_runtime_it_reads_types_with(self):
        # BT-7337: CI's lint job restores a runtime from its cache, and the program refuses one
        # that speaks another version of the build worker's protocol.
        self.assertIn("build-erlang", self.reaches("lint-beamtalk-stdlib"))


class LiveLanes(unittest.TestCase):
    """BT-7237: the ignored suites of `just coverage-rust` run side by side, none left out."""

    def test_every_binary_is_in_one_lane(self):
        ids = [*j.LIVE_LANES, "beamtalk-mcp::bin/beamtalk-mcp", "a-new-crate"]
        lanes = j.live_lanes(ids)
        self.assertEqual(sorted(i for lane in lanes for i in lane), sorted(ids))
        self.assertEqual(lanes[-1], ["a-new-crate", "beamtalk-mcp::bin/beamtalk-mcp"])

    def test_a_renamed_binary_is_reported(self):
        with self.assertRaises(SystemExit) as raised:
            j.live_lanes(["beamtalk-cli::cli"])
        self.assertIn("beamtalk-cli::repl_protocol", str(raised.exception))


@unittest.skipIf(os.name == "nt", "select on a pipe")
class StreamLines(unittest.TestCase):
    """BT-7237: a live suite's lines are printed as they come, and a hung test is named."""

    def test_an_unfinished_line_is_printed_while_it_waits(self):
        code = ("import sys, time; w = sys.stdout; w.write('one\\ntest hangs ... '); w.flush(); "
                "time.sleep(0.5); w.write('ok\\nend'); w.flush(); sys.exit(3)")
        with mock.patch.object(j, "out") as out:
            rc = j.stream_lines([sys.executable, "-c", code], "[lane 0]", None, None, idle=0.1)
        lines = [c.args[0] for c in out.call_args_list]
        self.assertEqual(rc, 3)
        self.assertIn("[lane 0] still running: test hangs ... ", lines)
        self.assertEqual([l for l in lines if "still running" not in l],
                         ["[lane 0] one", "[lane 0] test hangs ... ok", "[lane 0] end"])

    def test_a_process_left_behind_does_not_hold_the_run(self):
        # Silent, then one that keeps writing to the pipe.
        for left_behind in ("sleep 20", "for i in $(seq 200); do echo x; sleep 0.1; done"):
            code = f"import subprocess; subprocess.Popen(['sh', '-c', {left_behind!r}]); print('last', flush=True)"
            start = time.monotonic()
            with self.subTest(left_behind), mock.patch.object(j, "out") as out:
                self.assertEqual(j.stream_lines([sys.executable, "-c", code], "", None, None), 0)
                self.assertIn(mock.call(" last"), out.call_args_list)
                self.assertLess(time.monotonic() - start, 15)


class ArchiveMatchesRuntime(unittest.TestCase):
    """BT-6937: an archive packed at another commit than the runtime is named, not run."""

    def check(self, packed, built, recipe="run-test-mcp"):
        with tempfile.TemporaryDirectory() as tmp:
            root, into = Path(tmp, "root"), Path(tmp, "extracted")
            ebin = root / "runtime/_build/default/lib/beamtalk_workspace/ebin"
            ebin.mkdir(parents=True)
            (ebin / "beamtalk_workspace.app").write_text(
                '{application,beamtalk_workspace,\n  [{vsn,"%s"}]}.\n' % built)
            (into / "debug").mkdir(parents=True)
            if packed is not None:
                (into / "debug" / Path(j.ARCHIVE_VERSION_MARK).name).write_text(packed)
            with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "out") as out:
                ok = j.archive_matches_runtime(recipe, ["--target-dir-remap", str(into)])
            return ok, "\n".join(c.args[0] for c in out.call_args_list)

    def test_the_same_commit_passes(self):
        self.assertEqual(self.check("1.0.0-dev+aaa", "1.0.0-dev+aaa"), (True, ""))

    def test_another_commit_names_both_and_the_commands(self):
        ok, text = self.check("1.0.0-dev+aaa", "1.0.0-dev+bbb")
        self.assertFalse(ok)
        for part in ("1.0.0-dev+aaa", "1.0.0-dev+bbb", "just build", "just pack-rust-tests"):
            self.assertIn(part, text)

    def test_the_shard_hint_keeps_its_argument(self):
        _, text = self.check("a", "b", recipe="run-test-rust-shard")
        self.assertIn("`just test-rust-shard N`", text)

    def test_an_archive_that_does_not_say_is_refused(self):
        ok, text = self.check(None, "1.0.0-dev+bbb")
        self.assertFalse(ok)
        self.assertIn("just pack-rust-tests", text)

    def test_nextest_archives_the_mark(self):
        config = tomllib.loads((j.ROOT / ".config/nextest.toml").read_text(encoding="utf-8"))
        paths = [f"target/{i['path']}" for i in config["profile"]["default"]["archive"]["include"]]
        self.assertIn(j.ARCHIVE_VERSION_MARK, paths)


class CargoTargetDir(unittest.TestCase):
    """`build-rust` copies the plain binaries from wherever cargo put them (BT-6937)."""

    def test_build_bins_copies_from_cargo_target_dir(self):
        with tempfile.TemporaryDirectory() as tmp:
            root, elsewhere = Path(tmp, "root"), Path(tmp, "elsewhere")
            for base, text in ((root / "target", "old"), (elsewhere, "new")):
                (base / "debug").mkdir(parents=True)
                for b in j.BUNDLE_BINS:
                    (base / "debug" / f"{b}{j.EXE}").write_text(text)
            with mock.patch.object(j, "ROOT", root), mock.patch.object(j, "run", return_value=0), \
                    mock.patch.dict(os.environ, {"CARGO_TARGET_DIR": str(elsewhere)}):
                self.assertEqual(j.cmd_build_bins(None), 0)
                self.assertEqual(j.beamtalk_exe().read_text(), "new")

    def test_a_copy_a_suite_is_running_is_replaced_not_written_over(self):
        # `just ci` runs `lint` (which reaches `build-bins`) beside the suites that execute
        # the plain copy: writing into that file fails with ETXTBSY. A hard link stands for
        # the running process's hold on the old file.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp, "root")
            debug = root / "target/debug"
            debug.mkdir(parents=True)
            for b in j.BUNDLE_BINS:
                (debug / f"{b}{j.EXE}").write_text("new")
            with mock.patch.object(j, "ROOT", root):
                j.plain_dir().mkdir(parents=True)
                j.beamtalk_exe().write_text("old")
                held = Path(tmp, "held")
                os.link(j.beamtalk_exe(), held)
                j.install_plain_bins(debug)
                self.assertEqual((j.beamtalk_exe().read_text(), held.read_text()), ("new", "old"))
                self.assertEqual(sorted(p.name for p in j.plain_dir().iterdir()),
                                 sorted(f"{b}{j.EXE}" for b in j.BUNDLE_BINS))

    def test_the_target_dir_defaults_to_the_checkout_and_resolves_relative_to_it(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertEqual(j.cargo_target_dir(), j.ROOT / "target")
        with mock.patch.dict(os.environ, {"CARGO_TARGET_DIR": "out"}):
            self.assertEqual(j.cargo_target_dir(), j.ROOT / "out")


class RunOnly(unittest.TestCase):
    """BT-6089: the run-only recipes test the build in the tree and never build one."""

    def test_a_missing_build_fails_naming_it_and_runs_nothing(self):
        with tempfile.TemporaryDirectory() as root, \
                mock.patch.object(j, "ROOT", Path(root)), \
                mock.patch.object(j, "run") as run, mock.patch.object(j, "out") as out:
            code = j.cmd_run_lang(j.argparse.Namespace(what="bunit", extra=""))
        self.assertEqual(code, 1)
        run.assert_not_called()
        said = "\n".join(c.args[0] for c in out.call_args_list)
        self.assertIn("run-test-bunit: no build to test", said)
        self.assertIn("target/debug/beamtalk", said)

    def test_a_missing_archive_fails_naming_it(self):
        with tempfile.TemporaryDirectory() as root, mock.patch.object(j, "out") as out:
            self.assertFalse(j.require_archive("run-test-mcp", str(Path(root) / "x.tar.zst")))
        self.assertIn("x.tar.zst", out.call_args_list[0].args[0])

    def test_runtime_run_only_sets_the_switch_the_prehook_reads(self):
        seen = []

        def fake_capture(cmd, env=None, cwd=None):
            seen.append(env)
            return 0, "ok\n"

        with mock.patch.object(j, "require_build", return_value=True), \
                mock.patch.object(j, "capture", side_effect=fake_capture), mock.patch.object(j, "out"):
            self.assertEqual(j.cmd_runtime(j.argparse.Namespace(
                epmd_port="1", run_only=True, one_node=True, check_groups=False)), 0)
        self.assertTrue(seen and all(e["BEAMTALK_RUN_ONLY"] == "1" for e in seen))

    def test_isolation_run_only_sets_the_switch_and_passes_the_args_through(self):
        seen = []

        def fake_run(cmd, env=None, cwd=None):
            seen.append((cmd, env))
            return 0

        ns = j.argparse.Namespace(epmd_port="1", isolation_args=["reverse", "--part", "all", "--shard", "2/2"])
        with mock.patch.object(j, "require_build", return_value=True), mock.patch.object(j, "run", side_effect=fake_run):
            self.assertEqual(j.cmd_isolation(ns), 0)
        (cmd, env), = seen
        self.assertEqual(cmd[-5:], ["reverse", "--part", "all", "--shard", "2/2"])
        self.assertEqual(env["BEAMTALK_RUN_ONLY"], "1")

    def test_isolation_without_a_build_runs_nothing(self):
        with mock.patch.object(j, "require_build", return_value=False), mock.patch.object(j, "run") as run:
            self.assertEqual(j.cmd_isolation(j.argparse.Namespace(epmd_port="1", isolation_args=["reverse"])), 1)
        run.assert_not_called()

    def test_doctests_run_in_shard_one_only(self):
        with mock.patch.object(j, "cargo_summary", return_value=0) as cs, mock.patch.object(j, "out"):
            j.cmd_doctests(j.argparse.Namespace(shard="2"))
            cs.assert_not_called()
            j.cmd_doctests(j.argparse.Namespace(shard="1"))
            self.assertEqual(cs.call_count, 1)
            j.cmd_doctests(j.argparse.Namespace(shard=""))
            self.assertEqual(cs.call_count, 2)

    def test_pack_and_unpack_keep_symlinks_modes_and_refuse_another_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            src, dst, art = Path(tmp, "src"), Path(tmp, "dst"), Path(tmp, "art")
            for root in (src, dst):
                (root / "runtime/apps/beamtalk_stdlib/ebin").mkdir(parents=True)
                (root / "target/debug").mkdir(parents=True)
            (src / "runtime/_build/default/lib").mkdir(parents=True)
            (src / "runtime/_build/default/lib/x.beam").write_text("beam")
            os.symlink("x.beam", src / "runtime/_build/default/lib/link")
            (src / "runtime/.rebar3-compile.lock").write_text("")
            (src / "runtime/apps/beamtalk_stdlib/ebin/a.beam").write_text("a")
            for b in j.BUNDLE_BINS:
                f = src / f"target/debug/{b}{j.EXE}"
                f.write_text("bin")
                f.chmod(0o755)
            art.mkdir()
            with mock.patch.object(j, "ROOT", src), mock.patch.object(j, "out"), \
                    mock.patch.object(j, "run", return_value=0):
                (src / "target/debug/.beamtalk-build-workspace").write_text("")
                (art / j.RUST_ARCHIVE).write_text("")
                # `cargo` is mocked: pack the tars as `pack-build` does after it.
                j.tar_pack(art / j.BINS_TAR, [f"target/debug/{b}{j.EXE}" for b in j.BUNDLE_BINS])
                (src / j.WORKSPACE_MARK).write_text(str(src))
                j.tar_pack(art / j.BINS_TAR, [f"target/debug/{b}{j.EXE}" for b in j.BUNDLE_BINS] + [j.WORKSPACE_MARK])
                j.tar_pack(art / j.BEAM_TAR, j.BEAM_PATHS)
            with mock.patch.object(j, "ROOT", dst), mock.patch.object(j, "out") as out:
                self.assertEqual(j.cmd_unpack_build(j.argparse.Namespace(dir=str(art))), 1)
                self.assertIn("same path", "\n".join(c.args[0] for c in out.call_args_list))
            with mock.patch.object(j, "ROOT", src), mock.patch.object(j, "out"):
                shutil.rmtree(src / "runtime/_build")
                self.assertEqual(j.cmd_unpack_build(j.argparse.Namespace(dir=str(art))), 0)
            link = src / "runtime/_build/default/lib/link"
            self.assertTrue(link.is_symlink())
            self.assertEqual(os.readlink(link), "x.beam")
            if os.name != "nt":
                self.assertTrue(os.access(src / "target/debug/beamtalk", os.X_OK))
            # `bins` is also copied where extracting the nextest archive cannot replace it.
            with mock.patch.object(j, "ROOT", src):
                self.assertTrue(j.beamtalk_exe().is_file())
                self.assertEqual(j.beamtalk_exe().parent, src / "target/plain/debug")


@unittest.skipIf(os.name == "nt", "mise's directories don't follow HOME on Windows")
class HermeticHomeWithMise(unittest.TestCase):
    """`hermetic_home` where `cargo` is a shim of mise (`just ci-changed` on a Mac)."""

    # Like mise, a shim that runs only with its installs and its list of trusted files, and
    # leaves a cache. MISE_*_DIR wins over XDG_*_HOME, and that over HOME.
    SHIM = """#!/bin/sh
state="${MISE_STATE_DIR:-${XDG_STATE_HOME:-$HOME/.local/state}/mise}"
data="${MISE_DATA_DIR:-${XDG_DATA_HOME:-$HOME/.local/share}/mise}"
config="${MISE_CONFIG_DIR:-${XDG_CONFIG_HOME:-$HOME/.config}/mise}"
[ -e "$config/config.toml" ] || { echo "no global config"; exit 1; }
[ -e "$state/trusted-configs" ] || { echo "mise.toml is not trusted"; exit 1; }
[ -e "$data/installs/cargo" ] || { echo "cargo is not installed"; exit 1; }
echo "$HOME" > "$FIXTURE_LOG"
eval "$FIXTURE_TEST"
"""

    def hermetic_home(self, test=":", dirs=None):
        """Run it in a made-up home; `dirs` are variables to set, with paths below that home."""
        with tempfile.TemporaryDirectory() as tmp:
            home, bin_dir, log = Path(tmp, "home"), Path(tmp, "bin"), Path(tmp, "log")
            set_dirs = {var: str(home / rel) for var, rel in (dirs or {}).items()}
            env = {"HOME": str(home), "PATH": f"{bin_dir}{os.pathsep}/usr/bin{os.pathsep}/bin",
                   "FIXTURE_TEST": test, "FIXTURE_LOG": str(log), **set_dirs}
            bin_dir.mkdir()
            (bin_dir / "cargo").write_text(self.SHIM, encoding="utf-8")
            (bin_dir / "cargo").chmod(0o755)
            for var, xdg, rel, name in (("MISE_CONFIG_DIR", "XDG_CONFIG_HOME", ".config", "config.toml"),
                                        ("MISE_STATE_DIR", "XDG_STATE_HOME", ".local/state", "trusted-configs"),
                                        ("MISE_DATA_DIR", "XDG_DATA_HOME", ".local/share", "installs/cargo")):
                f = Path(set_dirs.get(var) or Path(set_dirs.get(xdg) or home / rel, "mise"), name)
                f.parent.mkdir(parents=True)
                f.touch()
            with mock.patch.dict(j.os.environ, env, clear=True), mock.patch.object(j, "out") as out:
                rc = j.hermetic_home({"beamtalk-cli": {"package": "beamtalk-cli"}}, [])
            ran_with = log.read_text(encoding="utf-8").strip() if log.exists() else None
            self.assertNotEqual(ran_with, str(home))
            return rc, ran_with is not None, [c.args[0] for c in out.call_args_list]

    def test_the_shim_runs_with_the_real_directories_of_mise(self):
        for dirs in ({},
                     {"XDG_CONFIG_HOME": "c", "XDG_STATE_HOME": "s", "XDG_DATA_HOME": "d"},
                     {"MISE_CONFIG_DIR": "mc", "MISE_STATE_DIR": "ms", "MISE_DATA_DIR": "md", "XDG_DATA_HOME": "d"}):
            with self.subTest(dirs=dirs):
                self.assertEqual(self.hermetic_home(dirs=dirs)[:2], (0, True))

    def test_a_write_below_the_empty_home_still_fails(self):
        for name in (".beamtalk", ".config"):
            with self.subTest(name=name):
                rc, ran, lines = self.hermetic_home(test=f'mkdir "$HOME/{name}"')
                self.assertEqual((rc, ran), (1, True))
                self.assertIn("❌ tests wrote under the fake HOME:", lines)

    def test_the_rust_tests_have_the_same_table(self):
        text = (j.ROOT / "crates/beamtalk-cli/tests/cli_common/mod.rs").read_text(encoding="utf-8")
        table = text.split("const MISE_DIRS", 1)[1].split("];\n", 1)[0]
        rows = re.findall(r'\("(\w+)", "(\w+)", (?:"([^"]+)"|MISE_CACHE_BASE)\)', table)
        mac, other = re.search(r'const MISE_CACHE_BASE.*?"([^"]+)"\n.*?"([^"]+)"\n', text, re.S).groups()
        cache = mac if sys.platform == "darwin" else other
        self.assertEqual([(var, xdg, rel or cache) for var, xdg, rel in rows], list(j.MISE_DIRS))

    @unittest.skipUnless(shutil.which("mise"), "needs mise")
    def test_mise_has_the_same_defaults(self):
        with tempfile.TemporaryDirectory() as home:
            env = {"HOME": home, "PATH": os.environ["PATH"], "MISE_OFFLINE": "1"}
            text = subprocess.run(["mise", "doctor", "--json"], env=env, cwd=home, encoding="utf-8",
                                  stdout=subprocess.PIPE, stderr=subprocess.DEVNULL).stdout
            with mock.patch.dict(j.os.environ, env, clear=True):
                ours = j.mise_dirs()
        dirs = json.loads(text)["dirs"]
        self.assertEqual({f"MISE_{name.upper()}_DIR": dirs[name] for name in ("config", "data", "state", "cache")}, ours)
