# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.ci_recipes (ported from test_check_ci_recipes.py, BT-6047): synthetic Justfile and workflow."""

import unittest

from ci_tool import ci_recipes as c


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


class UnknownRecipeCalls(unittest.TestCase):
    """BT-6339: every workflow and action is read, not only ci.yml."""

    def test_unknown_calls_names_the_first_word_only(self):
        known = set(RECIPES)
        text = "# just gone\njust --no-deps test-a gone-arg\njust renamed-recipe x\necho hi && just build"
        self.assertEqual(c.unknown_calls(text, known), {"renamed-recipe"})

    def test_step_texts_reads_jobs_and_composite_action_steps(self):
        wf = {"jobs": {"j": {"steps": [{"run": "just a"}, {"uses": "x"}]}}}
        action = {"runs": {"steps": [{"run": "just b"}]}}
        self.assertEqual(c.step_texts(wf), ["just a"])
        self.assertEqual(c.step_texts(action), ["just b"])

    def test_unknown_recipe_in_any_workflow_fails(self):
        docs = {
            ".github/workflows/nightly.yml": {"jobs": {"j": {"steps": [{"run": "just test-a\njust gone"}]}}},
            ".github/actions/x/action.yml": {"runs": {"steps": [{"run": "just build"}]}},
        }
        self.assertEqual(
            c.unknown_recipe_errors(RECIPES, docs),
            [".github/workflows/nightly.yml runs `just gone`, which is not a recipe in the Justfile"],
        )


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


class ActionInputs(unittest.TestCase):
    """BT-6090: a composite action's steps count for a job only when the job's inputs enable them."""

    ACTION = {
        "inputs": {"from-build": {"default": "false"}},
        "runs": {"steps": [
            {"run": "just build", "if": "inputs.from-build != 'true'"},
            {"run": "just unpack-build", "if": "inputs.from-build == 'true'"},
            {"run": "just run-test-x", "if": "github.event_name != 'pull_request' && inputs.from-build == 'true'"},
            {"run": "just lint"},
        ]},
    }
    KNOWN = {"build", "unpack-build", "run-test-x", "lint"}

    def found(self, given, outer=None):
        from unittest import mock
        with mock.patch.object(c.core, "load_yaml", return_value=self.ACTION):
            return c.action_recipes("./.github/actions/x", given, outer or {}, self.KNOWN)

    def test_the_default_builds(self):
        self.assertEqual(self.found({}), {"build", "lint"})

    def test_from_build_downloads_and_runs_only(self):
        self.assertEqual(self.found({"from-build": "true"}), {"unpack-build", "run-test-x", "lint"})

    def test_an_input_passed_down_from_the_caller_is_resolved(self):
        self.assertEqual(self.found({"from-build": "${{ inputs.from-build }}"}, {"from-build": "true"}),
                         {"unpack-build", "run-test-x", "lint"})
        self.assertEqual(self.found({"from-build": "${{ inputs.from-build }}"}, {"from-build": "false"}), {"build", "lint"})


class WindowsCi(unittest.TestCase):
    """BT-6048: the Windows `ci` list and the Unix one cannot drift silently."""

    def table(self, groups):
        return dict(TABLE, windows_ci_skips=groups)

    def errors(self, roots, groups):
        return c.check(RECIPES, WF, self.table(groups), windows_roots=roots)

    def test_roots_are_read_from_the_windows_ci_recipe(self):
        text = "[unix]\nci: build\n\n[windows]\nci: build lint test-a\n\n[windows]\nci-changed: ci\n"
        self.assertEqual(c.windows_ci_roots(text), ["build", "lint", "test-a"])
        self.assertEqual(c.windows_ci_roots("[unix]\nci: build\n"), [])

    def test_a_skip_group_with_a_reason_covers_what_windows_leaves_out(self):
        groups = [{"reason": "Linux only", "recipes": ["test-b"]}]
        self.assertEqual(self.errors(["build", "lint", "test-a", "fmt"], groups), [])

    def test_an_unlisted_difference_fails(self):
        errs = self.errors(["build", "lint", "test-a", "fmt"], [])
        self.assertTrue(any("`test-b`" in e and "Windows" in e for e in errs))

    def test_a_skip_needs_a_reason(self):
        errs = self.errors(["build", "lint", "test-a", "fmt"], [{"reason": " ", "recipes": ["test-b"]}])
        self.assertTrue(any("no reason" in e for e in errs))

    def test_a_stale_skip_fails(self):
        base = ["build", "lint", "test-a", "test-b", "fmt"]
        errs = self.errors(base, [{"reason": "r", "recipes": ["test-b", "nope"]}])
        self.assertTrue(any("`test-b` is reached by the Windows" in e for e in errs))
        self.assertTrue(any("`nope` is not a recipe" in e for e in errs))
        errs = self.errors(base, [{"reason": "r", "recipes": ["test-extra"]}])
        self.assertTrue(any("`test-extra` is not reached by the Unix" in e for e in errs))

    def test_windows_may_not_run_what_unix_does_not(self):
        errs = self.errors(["build", "lint", "test-a", "test-b", "fmt", "test-extra"], [])
        self.assertTrue(any("`test-extra`" in e and "Unix `ci` does not reach" in e for e in errs))

    def test_a_missing_windows_ci_recipe_fails(self):
        self.assertTrue(any("no `[windows]`" in e for e in self.errors([], [])))


if __name__ == "__main__":
    unittest.main()
