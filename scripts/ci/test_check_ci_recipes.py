# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for check_ci_recipes (BT-6047): synthetic Justfile and workflow."""

import unittest

import check_ci_recipes as c


def recipe(deps=(), body=()):
    return {
        "dependencies": [{"recipe": d} for d in deps],
        "body": [[line] for line in body],
    }


RECIPES = {
    "ci": recipe(["build"], ["ci_group ci-group-a 4380", "ci_group ci-group-b 4381"]),
    "ci-group-a": recipe(body=["just --no-deps test-a"]),
    "ci-group-b": recipe(body=["just test-b lint"]),
    "ci-changed": recipe(body=["just build", "just test-a", "just test-b", "just lint"]),
    "build": recipe(),
    "test-a": recipe(),
    "test-b": recipe(),
    "lint": recipe(["fmt-rust", "fmt-js"]),
    "fmt-rust": recipe(),
    "fmt-js": recipe(),
    "fmt": recipe(["fmt-rust", "fmt-js"]),
    "test-desktop": recipe(),
    "test-extra": recipe(),
}


def workflow(**jobs):
    return {"jobs": {j: {"steps": [{"run": "\n".join(f"just {r}" for r in rs)}]} for j, rs in jobs.items()}}


TABLE = {
    "jobs": {"t": ["test-a", "test-b", "fmt"], "d": ["test-desktop"]},
    "ci_only": {"test-desktop": "needs system packages"},
}
WF = workflow(t=["test-a", "test-b", "fmt"], d=["test-desktop"])


class CheckCiRecipes(unittest.TestCase):
    def test_consistent_setup_passes(self):
        self.assertEqual(c.check(RECIPES, WF, TABLE), [])

    def test_recipes_called_ignores_comments_and_arguments(self):
        known = set(RECIPES)
        text = "# just test-b\njust test-a count:1/2\njust --no-deps build lint"
        self.assertEqual(c.recipes_called(text, known), {"test-a", "build", "lint"})

    def test_unreached_recipe_not_ci_only_fails(self):
        wf = workflow(t=["test-a", "test-b", "fmt"], d=["test-desktop", "test-extra"])
        table = {"jobs": {"t": ["test-a", "test-b", "fmt"], "d": ["test-desktop", "test-extra"]},
                 "ci_only": {"test-desktop": "r"}}
        errs = c.check(RECIPES, wf, table)
        self.assertEqual(len(errs), 1)
        self.assertIn("test-extra", errs[0])

    def test_job_row_must_match_workflow(self):
        table = {"jobs": {"t": ["test-a", "fmt"], "d": ["test-desktop"]}, "ci_only": TABLE["ci_only"]}
        self.assertTrue(any("job `t`" in e for e in c.check(RECIPES, WF, table)))

    def test_missing_job_row_fails(self):
        table = {"jobs": {"t": ["test-a", "test-b", "fmt"]}, "ci_only": TABLE["ci_only"]}
        self.assertTrue(any("`d`" in e and "no row" in e for e in c.check(RECIPES, WF, table)))

    def test_ci_only_needs_a_reason(self):
        table = {"jobs": TABLE["jobs"], "ci_only": {"test-desktop": " "}}
        self.assertTrue(any("no reason" in e for e in c.check(RECIPES, WF, table)))

    def test_stale_ci_only_entries_fail(self):
        table = {"jobs": TABLE["jobs"], "ci_only": {"test-desktop": "r", "test-a": "r"}}
        errs = c.check(RECIPES, WF, table)
        self.assertTrue(any("`test-a` is reachable" in e for e in errs))

    def test_ci_changed_must_name_every_recipe_ci_reaches(self):
        recipes = dict(RECIPES, **{"ci-changed": recipe(body=["just build", "just test-a", "just lint"])})
        errs = c.check(recipes, WF, TABLE)
        self.assertEqual(len(errs), 1)
        self.assertIn("test-b", errs[0])

    def test_ci_changed_skip_needs_a_reason_and_must_be_real(self):
        recipes = dict(RECIPES, **{"ci-changed": recipe(body=["just build", "just test-a", "just lint"])})
        table = dict(TABLE, ci_changed_skips={"test-b": "gated by path elsewhere"})
        self.assertEqual(c.check(recipes, WF, table), [])
        table = dict(TABLE, ci_changed_skips={"test-b": ""})
        self.assertTrue(any("no reason" in e for e in c.check(recipes, WF, table)))
        table = dict(TABLE, ci_changed_skips={"test-a": "r", "test-b": "r"})
        self.assertTrue(any("named by `ci-changed`" in e for e in c.check(recipes, WF, table)))


if __name__ == "__main__":
    unittest.main()
