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


CHANGED = recipe(body=["just build", "just test-a", "just lint"])  # `ci-changed` that forgets test-b
WIN_BASE = ["build", "lint", "test-a", "fmt"]  # a Windows `ci` that leaves test-b out
UNIX_ONLY = "the Unix `ci` reaches `test-b` but the Windows `ci` neither runs it nor lists it under [[windows_ci_skips]] with a reason"


class CheckMessages(unittest.TestCase):
    """The exact problems `ci_recipes.check` reports, one scenario each (BT-6342)."""

    def table(self, **changes):
        return dict(TABLE, **changes)

    def assertProblems(self, expected, recipes=RECIPES, wf=WF, table=TABLE, windows=None):
        self.assertEqual(c.check(recipes, wf, table, None, windows), expected)

    def test_a_consistent_setup_has_no_problems(self):
        self.assertProblems([])

    def test_a_recipe_ci_yml_calls_but_ci_does_not_reach_and_no_ci_only_entry(self):
        wf = workflow(t=["test-a", "test-b", "fmt"], d=["test-desktop", "test-extra"])
        table = {"jobs": {"t": ["test-a", "test-b", "fmt"], "d": ["test-desktop", "test-extra"]},
                 "ci_only": {"test-desktop": "r"}}
        self.assertProblems(["ci.yml calls `just test-extra`, which `just ci` does not reach and is not on the "
                             "[ci_only] list: add it to `ci` or list it with a reason"], wf=wf, table=table)

    def test_a_job_row_that_differs_from_the_workflow(self):
        table = {"jobs": {"t": ["test-a", "fmt"], "d": ["test-desktop"]}, "ci_only": TABLE["ci_only"]}
        self.assertProblems(["job `t`: ci.yml runs ['fmt', 'test-a', 'test-b'], table says ['fmt', 'test-a']"], table=table)

    def test_a_workflow_job_without_a_row(self):
        table = {"jobs": {"t": ["test-a", "test-b", "fmt"]}, "ci_only": TABLE["ci_only"]}
        self.assertProblems(["ci.yml job `d` runs ['test-desktop'] but has no row in the table"], table=table)

    def test_a_row_without_a_workflow_job(self):
        table = {"jobs": {**TABLE["jobs"], "ghost": ["test-a"]}, "ci_only": TABLE["ci_only"]}
        self.assertProblems(["table row `ghost` names no job that runs a just recipe in ci.yml"], table=table)

    def test_ci_only_entries_that_are_blank_stale_or_not_recipes(self):
        cases = {
            "no reason": ({"test-desktop": " "}, ["[ci_only] `test-desktop` has no reason"]),
            "reachable from ci": ({"test-desktop": "r", "test-a": "r"},
                                  ["[ci_only] `test-a` is reachable from `just ci`; remove the entry"]),
            "not a recipe": ({"test-desktop": "r", "nope": "r"}, ["[ci_only] `nope` is not a recipe"]),
        }
        for name, (ci_only, expected) in cases.items():
            with self.subTest(name):
                self.assertProblems(expected, table={"jobs": TABLE["jobs"], "ci_only": ci_only})

    def test_ci_changed_that_never_names_a_recipe_ci_reaches(self):
        recipes = dict(RECIPES, **{"ci-changed": CHANGED})
        self.assertProblems(["`just ci` reaches `test-b` but `ci-changed` never names it (it may skip it by path, "
                             "but it has to say so)"], recipes=recipes)

    def test_ci_changed_skips(self):
        recipes = dict(RECIPES, **{"ci-changed": CHANGED})
        cases = {
            "with a reason": ({"test-b": "gated by path elsewhere"}, []),
            "without a reason": ({"test-b": ""}, ["[ci_changed_skips] `test-b` has no reason"]),
            "of a recipe ci-changed names": ({"test-a": "r", "test-b": "r"},
                                             ["[ci_changed_skips] `test-a` is named by `ci-changed`; remove the entry"]),
        }
        for name, (skips, expected) in cases.items():
            with self.subTest(name):
                self.assertProblems(expected, recipes=recipes, table=self.table(ci_changed_skips=skips))

    def test_windows_ci_that_matches_the_skip_list(self):
        table = self.table(windows_ci_skips=[{"reason": "Linux only", "recipes": ["test-b"]}])
        self.assertProblems([], table=table, windows=WIN_BASE)

    def test_windows_ci_that_differs_without_a_listed_skip(self):
        self.assertProblems([UNIX_ONLY], table=self.table(windows_ci_skips=[]), windows=WIN_BASE)

    def test_a_windows_skip_group_without_a_reason(self):
        table = self.table(windows_ci_skips=[{"reason": " ", "recipes": ["test-b"]}])
        self.assertProblems(["[[windows_ci_skips]] group ['test-b'] has no reason"], table=table, windows=WIN_BASE)

    def test_stale_windows_skips(self):
        table = self.table(windows_ci_skips=[{"reason": "r", "recipes": ["test-b", "nope", "test-extra"]}])
        self.assertProblems([
            "[[windows_ci_skips]] `nope` is not a recipe",
            "[[windows_ci_skips]] `test-b` is reached by the Windows `ci`; remove the entry",
            "[[windows_ci_skips]] `test-extra` is not reached by the Unix `ci`; remove the entry",
        ], table=table, windows=[*WIN_BASE[:3], "test-b", "fmt"])

    def test_windows_ci_that_runs_a_recipe_unix_ci_does_not_reach(self):
        self.assertProblems(["the Windows `ci` runs `test-extra`, which the Unix `ci` does not reach"],
                            table=self.table(windows_ci_skips=[]), windows=[*WIN_BASE[:3], "test-b", "fmt", "test-extra"])

    def test_no_windows_ci_recipe(self):
        self.assertProblems(["no `[windows]` `ci:` recipe found in the Justfile (the Windows `ci` list)"],
                            table=self.table(windows_ci_skips=[]), windows=[])

    def test_recipes_called_by_a_recipe_body_follow_just_dependencies_not_comments_or_arguments(self):
        text = "# just test-b\njust test-a count:1/2\njust --no-deps build lint\nci_group ci-group-a 4380\nfoo && just fmt"
        self.assertEqual(sorted(c.recipes_called(text, set(RECIPES))), ["build", "ci-group-a", "fmt", "lint", "test-a"])

    def test_windows_roots_come_from_the_windows_ci_recipe_only(self):
        text = "[unix]\nci: build\n\n[windows]\nci: build lint test-a\n\n[windows]\nci-changed: ci\n"
        self.assertEqual(c.windows_ci_roots(text), ["build", "lint", "test-a"])
        self.assertEqual(c.windows_ci_roots("[unix]\nci: build\n"), [])


class OneSystemRecipes(unittest.TestCase):
    """BT-7246: a `[linux]` recipe is missing from `just --dump` on a Mac, which failed this check there."""

    def names(self, text):
        return [e.split("`")[1] for e in c.one_system_errors({"Justfile": text})]

    def test_a_recipe_for_linux_or_macos_alone_is_named(self):
        text = "[linux]  # why\na OUT=\"x\":\n    true\n\n[private]\n[macos]\nb: a\n\n[linux, private]\n# why\n@c:\n"
        self.assertEqual(self.names(text), ["a", "b", "c"])

    def test_unix_windows_unmarked_and_twins_pass(self):
        text = ("[unix]\na:\n\n[windows]\na:\n\nb:\n\n[linux]\nc:\n\n[macos]\nc:\n\n[linux]\n[macos]\nd:\n"
                "\n[windows]\ne:\n")
        self.assertEqual(self.names(text), [])

    def test_the_message_names_the_file_and_the_remedy(self):
        self.assertEqual(c.one_system_errors({"x.just": "[linux]\na:\n"}), [
            "x.just: `a` is a recipe on linux only: mark it `[unix]`, or add a twin for the other system "
            "(`just --dump` leaves it out there, so this check fails)"])


if __name__ == "__main__":
    unittest.main()
