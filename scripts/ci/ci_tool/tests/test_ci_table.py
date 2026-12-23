# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.ci_table (BT-6086)."""

import copy
import unittest

from ci_tool import ci_table as c
from ci_tool import core
from ci_tool.tests.cli_run import run_cli

TABLE = {
    "job": {
        "a": {"group": "g", "needs": ["changes"], "gates": ["code"], "shards": 3, "recipes": ["x"]},
        "b": {"group": "g", "needs": ["changes", "a"], "gates": ["rust"], "shards": 1, "recipes": []},
    },
    "gate": {
        "rust": {"scope": "ci", "patterns": ["crates/*", "Justfile"]},
        "order_harness": {"scope": "internal", "patterns": ["h/*"]},
        "order_runtime": {"scope": "internal", "patterns": ["r/*"]},
        "order_stdlib": {"scope": "internal", "patterns": ["s/*"]},
        "mine": {"scope": "local", "patterns": ["m/*"]},
    },
}

JOBS = {
    "changes": {"outputs": {"code": "", "rust": "", "shards": "", "erlang_order": ""}},
    "a": {
        "needs": "changes",
        "if": "needs.changes.outputs.code == 'true'",
        "strategy": {"matrix": {"shard": c.matrix_expression("a")}},
    },
    "b": {"needs": ["changes", "a"], "if": "needs.changes.outputs.rust == 'true'"},
    "ci-ok": {"needs": ["changes", "a", "b"]},
}


def problems(table=TABLE, jobs=JOBS):
    return c.check(table, jobs, core.REPO_ROOT / "does-not-exist")


class Reader(unittest.TestCase):
    def test_shard_matrix_lists_only_sharded_jobs(self):
        self.assertEqual(c.shard_matrix(TABLE), {"a": [1, 2, 3]})
        self.assertEqual(c.shard_count(TABLE, "b"), 1)

    def test_gates_match_globs_where_star_crosses_slashes(self):
        self.assertTrue(c.gate_matches(TABLE, "rust", ["crates/x/y/z.rs"]))
        self.assertTrue(c.gate_matches(TABLE, "rust", ["Justfile"]))
        self.assertFalse(c.gate_matches(TABLE, "rust", ["docs/Justfile", "other"]))
        self.assertFalse(c.gate_matches(TABLE, "rust", []))

    def test_gate_values_leave_out_internal_and_local_gates(self):
        self.assertEqual(c.gate_values(TABLE, ["crates/a"], {}), {"rust": "true", "erlang_order": "none"})

    def test_all_and_overrides(self):
        self.assertEqual(c.gate_values(TABLE, None, {"rust": "false", "erlang_order": "none"}),
                         {"rust": "false", "erlang_order": "none"})
        self.assertEqual(c.gate_values(TABLE, None, {})["erlang_order"], "both")

    def test_erlang_order(self):
        order = lambda *paths: c.erlang_order(TABLE, list(paths))  # noqa: E731
        self.assertEqual(order("h/x"), "both")  # the harness runs both parts
        self.assertEqual(order("h/x", "r/x"), "both")
        self.assertEqual(order("r/x", "s/x"), "both")
        self.assertEqual(order("r/x"), "runtime")
        self.assertEqual(order("s/x"), "stdlib")
        self.assertEqual(order("elsewhere"), "none")


class Check(unittest.TestCase):
    def test_a_consistent_table_has_no_problems(self):
        self.assertEqual(problems(), [])

    def test_a_job_without_a_row_and_a_row_without_a_job(self):
        jobs = dict(JOBS, extra={"needs": "changes"})
        self.assertIn("extra: a ci.yml job with no row in scripts/ci/ci-table.toml", problems(jobs=jobs))
        table = copy.deepcopy(TABLE)
        table["job"]["gone"] = dict(table["job"]["b"])
        self.assertTrue(any(p.startswith("gone: a row") for p in problems(table)))

    def test_needs_gates_and_shards_must_agree_with_ci_yml(self):
        table = copy.deepcopy(TABLE)
        table["job"]["b"]["needs"] = ["changes"]
        table["job"]["b"]["gates"] = ["code"]
        table["job"]["a"]["shards"] = 4
        found = problems(table)
        self.assertTrue(any(p.startswith("b: needs") for p in found), found)
        self.assertTrue(any(p.startswith("b: its `if:`") for p in found), found)
        self.assertEqual(c.shard_matrix(table)["a"], [1, 2, 3, 4])  # the matrix is the expression: no literal to differ

    def test_a_literal_matrix_is_rejected(self):
        jobs = copy.deepcopy(JOBS)
        jobs["a"]["strategy"]["matrix"]["shard"] = [1, 2, 3]
        self.assertTrue(any(p.startswith("a: matrix `shard` must be") for p in problems(jobs=jobs)))

    def test_an_unsharded_job_has_no_shard_matrix(self):
        jobs = copy.deepcopy(JOBS)
        jobs["b"]["strategy"] = {"matrix": {"shard": [1]}}
        self.assertIn("b: has a `shard` matrix but the table says 1 shard", problems(jobs=jobs))

    def test_gates_need_changes_outputs_and_the_table_needs_every_output(self):
        jobs = copy.deepcopy(JOBS)
        del jobs["changes"]["outputs"]["rust"]
        found = problems(jobs=jobs)
        self.assertIn("b: gate `rust` is not an output of the `changes` job", found)
        self.assertIn("gate rust: scope ci but `changes` has no output `rust`", found)
        jobs = copy.deepcopy(JOBS)
        jobs["changes"]["outputs"]["stray"] = ""
        self.assertIn("`changes` output `stray` is no gate in the table", problems(jobs=jobs))

    def test_changes_must_emit_the_shards(self):
        jobs = copy.deepcopy(JOBS)
        del jobs["changes"]["outputs"]["shards"]
        self.assertIn("the `changes` job must emit a `shards` output", problems(jobs=jobs))

    def test_a_bad_scope_or_empty_gate(self):
        table = copy.deepcopy(TABLE)
        table["gate"]["mine"] = {"scope": "elsewhere", "patterns": []}
        found = problems(table)
        self.assertTrue(any("scope 'elsewhere'" in p for p in found), found)
        self.assertIn("gate mine: no patterns", found)


class RunOnly(unittest.TestCase):
    """BT-6090: a job that needs `build` calls run-only recipes, never one that builds."""

    def run_problems(self, table):
        return c.check_run_only(table, core.REPO_ROOT)

    def table(self, recipes, needs=("changes", "build")):
        return {"job": {"t": {"needs": list(needs), "recipes": recipes}}}

    def test_a_run_only_recipe_of_a_consumer_is_fine(self):
        self.assertEqual(self.run_problems(self.table(["run-test-bunit", "run-test-stdlib"])), [])

    def test_a_consumer_that_calls_a_building_recipe_is_reported(self):
        found = self.run_problems(self.table(["test-bunit"]))
        self.assertEqual(found, ["t: needs `build` but calls `test-bunit`, which builds; call `run-test-bunit`"])

    def test_a_job_that_builds_for_itself_may_call_the_plain_recipe(self):
        self.assertEqual(self.run_problems(self.table(["test-bunit"], needs=("changes",))), [])

    def test_a_run_recipe_the_justfile_does_not_define_is_reported(self):
        self.assertEqual(self.run_problems(self.table(["run-no-such-thing"])), ["t: `run-no-such-thing` is not a recipe in the Justfile"])

    def test_a_recipe_without_a_run_form_is_fine_in_a_consumer(self):
        self.assertEqual(self.run_problems(self.table(["dialyzer", "unpack-build"])), [])


class RealTable(unittest.TestCase):
    """The checked-in table against the checked-in workflows, actions and Justfile."""

    def test_it_agrees_with_ci_yml_and_the_files_that_read_it(self):
        table = c.load()
        self.assertEqual(c.check(table, core.load_jobs(core.REPO_ROOT / core.CI_WORKFLOW)), [])

    def test_every_sharded_job_of_ci_yml_reads_its_matrix_from_the_table(self):
        table = c.load()
        self.assertEqual(sorted(c.shard_matrix(table)), ["test-corpus", "test-runtime-order", "test-rust"])


# Each case: the changed paths, and the gates `bt-ci ci-table gates` must set to anything but `false`
# (`erlang_order`: anything but `none`). Every other gate must be `false` / `none`. The values were
# the old shell step's output for the same lists (BT-6086); they are explicit here (BT-6342).
GATE_CASES = {
        "actions": ([".github/actions/corpus-tier/action.yml"], {"desktop": "true", "exec": "true", "fixture_readers": "true", "learn": "true", "rust": "true", "vscode": "true"}),
        "both-order": (["runtime/apps/beamtalk_runtime/src/x.erl", "runtime/apps/beamtalk_stdlib/src/y.erl"], {"erlang_order": "both", "learn": "true", "runtime": "true"}),
        "broker": (["crates/beamtalk-desktop-broker/a.rs"], {"desktop": "true", "learn": "true", "rust": "true"}),
        "cargo": (["Cargo.lock"], {"desktop": "true", "exec": "true", "fixture_readers": "true", "learn": "true", "rust": "true"}),
        "ci-yml": ([".github/workflows/ci.yml"], {"desktop": "true", "exec": "true", "fixture_readers": "true", "learn": "true", "rust": "true", "vscode": "true"}),
        "cli-core-diff": (["crates/beamtalk-cli/src/commands/build_stdlib/a.rs"], {"core_diff_modes": "true", "learn": "true", "rust": "true"}),
        "crates-core": (["crates/beamtalk-core/src/lib.rs"], {"fixture_readers": "true", "learn": "true", "rust": "true"}),
        "desktop": (["desktop/src-tauri/x.rs"], {"desktop": "true"}),
        "docs": (["docs/foo.md"], {}),
        "empty": ([], {}),
        "exec": (["crates/beamtalk-exec/src/lib.rs"], {"exec": "true", "learn": "true", "rust": "true", "os_dependent": "true"}),
        "harness": (["scripts/ci/eunit-isolation.escript"], {"erlang_order": "both", "rust": "true"}),
        "hrl": (["runtime/apps/beamtalk_runtime/include/beamtalk.hrl"], {"erlang_order": "runtime", "learn": "true", "runtime": "true", "vscode": "true"}),
        "justfile": (["Justfile"], {"core_diff_modes": "true", "desktop": "true", "erlang_order": "both", "fixture_readers": "true", "learn": "true", "rust": "true", "vscode": "true"}),
        "learn": (["docs/learning/ch1.md"], {"learn": "true"}),
        "mixed": (["README.md", "crates/beamtalk-lsp/x.rs", "examples/a.bt"], {"learn": "true", "rust": "true"}),
        "os-bunit": (["stdlib/test/file_links_test.bt"], {"learn": "true", "os_dependent": "true"}),
        "os-job": (["scripts/ci/os_tests.py"], {"os_dependent": "true", "rust": "true"}),
        "os-path": (["runtime/apps/beamtalk_workspace/src/beamtalk_repl_paths.erl"], {"erlang_order": "runtime", "learn": "true", "os_dependent": "true", "runtime": "true"}),
        "os-rust": (["crates/beamtalk-workspace/src/pid_liveness.rs"], {"desktop": "true", "learn": "true", "os_dependent": "true", "rust": "true"}),
        "os-stdlib": (["runtime/apps/beamtalk_stdlib/src/beamtalk_file.erl"], {"erlang_order": "stdlib", "learn": "true", "os_dependent": "true", "runtime": "true"}),
        "rebar": (["runtime/rebar.config.script"], {"erlang_order": "both", "learn": "true", "otp_window": "true", "runtime": "true"}),
        "repl": (["crates/beamtalk-repl/src/a.rs"], {"fixture_readers": "true", "learn": "true", "rust": "true"}),
        "runtime-fixture": (["runtime/apps/beamtalk_runtime/test/fixtures/a.json"], {"erlang_order": "runtime", "fixture_readers": "true", "learn": "true", "runtime": "true", "vscode": "true"}),
        "runtime-src": (["runtime/apps/beamtalk_runtime/src/x.erl"], {"erlang_order": "runtime", "learn": "true", "runtime": "true"}),
        "scripts-ci": (["scripts/ci/foo.py"], {"rust": "true"}),
        "section": (["crates/beamtalk-core/tests/fixtures/section_divider_grammar_cases.json"], {"fixture_readers": "true", "learn": "true", "rust": "true", "vscode": "true"}),
        "stdlib-only": (["runtime/apps/beamtalk_stdlib/src/y.erl"], {"erlang_order": "stdlib", "learn": "true", "runtime": "true"}),
        "tool-versions": ([".tool-versions"], {"otp_window": "true", "os_dependent": "true"}),
        "toolchain": (["rust-toolchain.toml"], {"exec": "true", "rust": "true"}),
        "vscode": (["editors/vscode/src/a.ts"], {"vscode": "true"}),
        "window": (["otp-support.toml"], {"otp_window": "true"}),
        "workspace-only": (["runtime/apps/beamtalk_workspace/src/z.erl"], {"erlang_order": "runtime", "learn": "true", "runtime": "true"}),
}
ALL_GATES = ["core_diff_modes", "desktop", "erlang_order", "exec", "fixture_readers", "learn", "os_dependent", "otp_window",
             "runtime", "rust", "vscode"]


def gates_for(paths):
    result = run_cli("ci-table", "gates", stdin="\n".join(paths) + "\n")
    assert result["exit"] == 0 and result["stderr"] == "", result
    return dict(line.split("=", 1) for line in result["stdout"].splitlines())


class RealGates(unittest.TestCase):
    """`bt-ci ci-table gates` on the real scripts/ci/ci-table.toml, for realistic lists of changed paths (BT-6342)."""

    def test_each_list_of_paths_sets_exactly_the_expected_gates(self):
        for name, (paths, expected) in sorted(GATE_CASES.items()):
            wanted = {g: expected.get(g, "none" if g == "erlang_order" else "false") for g in ALL_GATES}
            with self.subTest(name):
                self.assertEqual(gates_for(paths), wanted)

    def test_the_cases_reach_every_value_of_every_gate(self):
        # A gate that is never true (or never false) in the corpus is not pinned.
        for gate in ALL_GATES:
            seen = {gates_for(paths)[gate] for paths, _ in GATE_CASES.values()}
            wanted = {"both", "runtime", "stdlib", "none"} if gate == "erlang_order" else {"true", "false"}
            self.assertEqual(seen, wanted, gate)

    def test_no_paths_sets_the_same_gates_and_all_of_them_off(self):
        self.assertEqual(gates_for([]), {g: ("none" if g == "erlang_order" else "false") for g in ALL_GATES})


if __name__ == "__main__":
    unittest.main()
