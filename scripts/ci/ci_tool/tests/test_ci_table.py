# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.ci_table (BT-6086)."""

import copy
import unittest

from ci_tool import ci_table as c
from ci_tool import core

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


if __name__ == "__main__":
    unittest.main()
