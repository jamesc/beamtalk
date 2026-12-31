# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for os_tests (BT-6879): no OS-dependent test file is left out without a reason.

`[gate.os_dependent]` of ci-table.toml is the one list of what `just test-os-dependent`
runs. These tests read every EUnit and BUnit test file for the operating-system APIs
below: one that uses them is in the list, or is in `NOT_RUN` with the reason.
"""

import fnmatch
import io
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import just_recipes as j
import os_tests

ROOT = j.ROOT

ERLANG_API = re.compile(
    r"os:type\(|open_port\(|spawn_executable|make_symlink|read_link|change_mode|"
    r"beamtalk_exec_port|beamtalk_(?:reactive_)?subprocess|beamtalk_console:|beamtalk_os:|"
    r"os:cmd\(|os:find_executable|os:getenv\(\"(?:HOME|USERPROFILE)\"|file:make_link|file:rename")
BEAMTALK_API = re.compile(
    r"\b(?:File|FileHandle|FileInfo|Subprocess|ReactiveSubprocess|Port|OS|Console|System)\s+"
    r"(?:class\s+)?[a-z]\w*")

# Test files that name one of those APIs and do not run on macOS with the
# rest. All of them run on Linux on every pull request and in the nightly everywhere.
NOT_RUN = {
    "stdlib/test/binary_string_equality_test.bt": "String against Binary; a file only supplies the bytes",
    "stdlib/test/native_actor_spawn_failure_test.bt": "a failing init in the caller; no subprocess behaviour",
    "stdlib/test/json_test_suite_test.bt": "JSON conformance; files only supply the input",
    "stdlib/test/printable_protocol_test.bt": "protocol conformance of the class, no port is opened",
    "stdlib/test/string_print_string_escape_test.bt": "string escapes; a file only supplies the corpus",
    "runtime/apps/beamtalk_compiler/test/beamtalk_build_worker_tests.erl":
        "a port only to see the worker's node end: nightly",
    "runtime/apps/beamtalk_compiler/test/beamtalk_compiler_port_tests.erl": "the compiler port: nightly",
    "runtime/apps/beamtalk_runtime/test/beamtalk_dist_failure_class_tests.erl": "distribution: full-env.yml and nightly",
    "runtime/apps/beamtalk_runtime/test/beamtalk_dist_test_helper_tests.erl":
        "the distribution test helper: full-env.yml and nightly",
    "runtime/apps/beamtalk_runtime/test/beamtalk_dist_tls_tests.erl": "distribution: full-env.yml and nightly",
    "runtime/apps/beamtalk_runtime/test/beamtalk_native_actor_announce_tests.erl": "announcements of a native actor",
    "runtime/apps/beamtalk_runtime/test/beamtalk_package_tests.erl":
        "queries about packages; a link is only an example of a README that is no regular file: nightly",
    "runtime/apps/beamtalk_runtime/test/beamtalk_process_navigation_tests.erl": "process listing, not subprocess I/O",
    "runtime/apps/beamtalk_runtime/test/beamtalk_runtime_sup_tests.erl": "supervision tree children",
    "runtime/apps/beamtalk_runtime/test/beamtalk_stdlib_tests.erl": "class registration",
    "runtime/apps/beamtalk_stdlib/test/beamtalk_arg_type_error_tests.erl": "argument type errors, raised before any I/O",
    "runtime/apps/beamtalk_test_support/test/beamtalk_test_support_helpers_tests.erl":
        "the test helpers put HOME back",
    "runtime/apps/beamtalk_workspace/test/beamtalk_native_function_tests.erl":
        "finding a function in Erlang text; no subprocess is started",
    "runtime/apps/beamtalk_workspace/test/beamtalk_release_launcher_tests.erl": "release launchers: nightly",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_eval_tests.erl":
        "the OS only decides whether a script can stand in for the compiler: nightly",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_json_tests.erl": "JSON encoding; a port only as a value",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_ops_browse_tests.erl": "class browsing",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_ops_edit_tests.erl":
        "one symlink refusal, whose rule beamtalk_repl_paths_tests covers",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_ops_load_tests.erl":
        "loading a project; the OS only decides whether the disk takes a name that is not UTF-8, which macOS does not",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_ops_state_tests.erl":
        "where README.md and AGENTS.md may link to; beamtalk_repl_paths_tests covers links out of the project",
    "runtime/apps/beamtalk_workspace/test/beamtalk_repl_server_tests.erl":
        "the REPL server; HOME only redirects its port file",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_edit_interleaving_tests.erl":
        "edit ordering; a rename only swaps the file in",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_dependency_sync_tests.erl":
        "which code a sync loads; a file is only renamed to supply a module",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_sup_tests.erl":
        "the OS only decides whether a script can stand in for the compiler: nightly",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_sync_removal_tests.erl":
        "one link to a project; beamtalk_workspace_file_tests covers names on each platform",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_sync_build_parity_tests.erl":
        "compares generated code; a subprocess only runs `beamtalk build`",
    "runtime/apps/beamtalk_workspace/test/beamtalk_workspace_test_runs_tests.erl":
        "a second node, started through beamtalk_exec_port, whose own tests are run: nightly",
}


def uses_os_api(path):
    erlang = path.suffix == ".erl"
    comment = "%" if erlang else "//"
    code = "\n".join(line for line in path.read_text(encoding="utf-8").splitlines()
                     if not line.lstrip().startswith(comment))
    return bool((ERLANG_API if erlang else BEAMTALK_API).search(code))


def test_files():
    found = [*ROOT.glob("runtime/apps/*/test/*_tests.erl"), *ROOT.glob("stdlib/test/*.bt")]
    return {p.relative_to(ROOT).as_posix(): p for p in found}


def selected_files():
    modules, tests, _ = os_tests.selection()
    eunit = [p for p in test_files() if p.endswith(".erl") and Path(p).stem in modules]
    return set(eunit) | set(tests)


class Selection(unittest.TestCase):
    def test_every_os_dependent_test_file_is_run_or_listed(self):
        run = selected_files()
        left_out = sorted(name for name, path in test_files().items()
                          if name not in run and name not in NOT_RUN and uses_os_api(path))
        self.assertEqual(left_out, [], "add each to [gate.os_dependent] in ci-table.toml, or to NOT_RUN")

    def test_the_exceptions_are_current(self):
        run, files = selected_files(), test_files()
        for name in NOT_RUN:
            self.assertIn(name, files)
            self.assertNotIn(name, run, f"{name} is run: drop it from NOT_RUN")
            self.assertTrue(uses_os_api(files[name]), f"{name} no longer uses an OS API")

    def test_every_path_sensitive_module_is_run(self):
        modules, _, _ = os_tests.selection()
        self.assertEqual(sorted(set(j.path_modules()[0]) - set(modules)), [])

    def test_every_gated_erlang_source_is_called_by_a_run_test(self):
        table = os_tests.ci_table.load(ROOT)
        run = "\n".join((ROOT / p).read_text(encoding="utf-8") for p in selected_files())
        uncalled = [p for p in os_tests.matching(ROOT, table, "runtime/apps/*/src/*.erl")
                    if not re.search(rf"\b{Path(p).stem}\b", run)]
        self.assertEqual(uncalled, [], "a change to it starts the job, but no test there calls it")

    def test_every_run_module_has_its_source_in_the_gate(self):
        table = os_tests.ci_table.load(ROOT)
        modules, _, _ = os_tests.selection()
        tested = {m.removesuffix("_tests") for m in modules}
        missing = [p.relative_to(ROOT).as_posix() for p in ROOT.glob("runtime/apps/*/src/*.erl")
                   if p.stem in tested
                   and not os_tests.ci_table.gate_matches(table, "os_dependent", [p.relative_to(ROOT).as_posix()])]
        self.assertEqual(sorted(missing), [], "its tests run there, but a change to it does not start the job")

    def test_the_gate_names_the_rust_files_that_are_run(self):
        table = os_tests.ci_table.load(ROOT)
        gated = {p for p in table["gate"]["os_dependent"]["patterns"] if p.startswith("crates/")}
        run = set()
        for name, args in os_tests.RUST_TESTS:
            crate = "crates/" + name
            modules = [a.removesuffix("::").replace("::", "/") for a in args if a.endswith("::")]
            run |= {f"{crate}/src/{m}.rs" for m in modules} or {crate + "/*"}
        self.assertEqual(gated, run)

    def test_every_test_file_of_beamtalk_exec_is_run(self):
        # `--workspace` with named targets runs only the named ones, where `-p` ran them all.
        args = dict(os_tests.RUST_TESTS)["beamtalk-exec"]
        named = {name for flag, name in zip(args, args[1:]) if flag == "--test"}
        self.assertEqual(named, {p.stem for p in (ROOT / "crates/beamtalk-exec/tests").glob("*.rs")})
        # Nor a library or a second binary, whose unit tests `-p` would run.
        source = ROOT / "crates/beamtalk-exec"
        self.assertFalse((source / "src/lib.rs").exists() or (source / "src/bin").exists())
        self.assertEqual((source / "Cargo.toml").read_text(encoding="utf-8").count("[[bin]]"), 1)

    def test_copies_left_by_a_killed_run_are_not_selected(self):
        with tempfile.TemporaryDirectory() as tmp:
            left = Path(tmp) / os_tests.BUNIT_RUN_DIR
            left.mkdir(parents=True)
            (left / "subprocess_test.bt").write_text("a", encoding="utf-8")
            self.assertEqual(os_tests.selection(Path(tmp))[1], [])

    def test_every_gate_pattern_matches_a_file(self):
        table = os_tests.ci_table.load(ROOT)
        files = subprocess.run(["git", "ls-files"], cwd=ROOT, check=True, capture_output=True,
                               text=True).stdout.splitlines()
        for pattern in table["gate"]["os_dependent"]["patterns"]:
            self.assertTrue(any(fnmatch.fnmatchcase(f, pattern) for f in files), pattern)


class Main(unittest.TestCase):
    def test_prints_on_a_cp1252_console(self):
        console = io.TextIOWrapper(io.BytesIO(), encoding="cp1252")
        with mock.patch.object(sys, "stdout", console), mock.patch.dict(os.environ), \
                mock.patch.object(os_tests, "build", lambda: 0), \
                mock.patch.object(os_tests, "eunit", lambda _: 0), \
                mock.patch.object(os_tests, "bunit", lambda *_: 0), \
                mock.patch.object(j, "run", lambda *_, **__: 0):
            self.assertEqual(os_tests.main(["--epmd-port=1"]), 0)


class Build(unittest.TestCase):
    def test_the_whole_workspace_is_built_with_the_features_of_the_tests(self):
        with mock.patch.object(j, "run", return_value=0) as run:
            self.assertEqual(os_tests.build(), 0)
        cargo = run.call_args_list[0].args[0]
        # As every stage after it, or cargo compiles beamtalk-core and what uses it twice.
        self.assertIn("--workspace", cargo)
        self.assertIn("--test", cargo)

    @unittest.skipIf(j.IS_WINDOWS, "one node there")
    def test_eunit_takes_the_binary_as_given(self):
        with mock.patch.object(j, "eunit_node_groups", return_value=0) as groups:
            self.assertEqual(os_tests.eunit(["a_tests", "b_tests"]), 0)
        env, *args = groups.call_args.args
        self.assertEqual((env["BEAMTALK_RUN_ONLY"], args), ("1", ["--only", "a_tests,b_tests"]))


class Bunit(unittest.TestCase):
    def test_runs_copies_with_their_own_fixtures_and_removes_them(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "stdlib/test/fixtures/sub").mkdir(parents=True)
            (root / "stdlib/test/a_test.bt").write_text("a", encoding="utf-8")
            (root / "stdlib/test/fixtures/sub/f.bt").write_text("f", encoding="utf-8")
            seen = []

            def fake_run(cmd, cwd=None, env=None):
                run_dir = cwd / cmd[-1]
                seen.extend(sorted(p.relative_to(run_dir).as_posix() for p in run_dir.rglob("*") if p.is_file()))
                return 3

            with mock.patch.object(j, "run", fake_run):
                rc = os_tests.bunit(["stdlib/test/a_test.bt"], ["stdlib/test/fixtures/sub/f.bt"], root)
            self.assertEqual((rc, seen), (3, ["a_test.bt", "fixtures/sub/f.bt"]))
            self.assertFalse((root / os_tests.BUNIT_RUN_DIR).exists())


if __name__ == "__main__":
    unittest.main()
