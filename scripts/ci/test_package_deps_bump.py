# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""package_deps_bump.py and package-deps-bump.yml (BT-6217).

The script runs against a fixture project (a beamtalk.toml and beamtalk.lock in a
temp dir) and a recording fake `Runner`: no git remote, registry or GitHub write is
reachable. One test also feeds it the real `beamtalk deps outdated --format json`
output for a fixture registry (a local directory index) when a built binary exists.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import yaml

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(HERE))
import package_deps_bump as bump  # noqa: E402

WORKFLOW = ROOT / ".github/workflows/package-deps-bump.yml"

MANIFEST = """# a package
[package]
name = "app"
version = "0.1.0"
# yaml = "9.9.9"   (a comment, not a dependency)

[dependencies]
json = "1.0.0"
yaml = "0.2.0"  # keep
git_dep = { git = "https://example.invalid/g.git", tag = "v1.0.0" }

[registry]
url = "https://example.invalid/registry"
"""


class FakeRunner(bump.Runner):
    """Records every command; answers `gh api` from fixtures; fakes `beamtalk`."""

    def __init__(self, project, open_prs=(), fail_on=None):
        self.project = Path(project)
        self.calls = []
        self.open_prs = list(open_prs)
        self.fail_on = fail_on
        self.next_number = 100

    def run(self, argv, check=True):
        self.calls.append(list(argv))
        if self.fail_on and self.fail_on in argv:
            if check:
                raise bump.BumpError(f"`{' '.join(argv)}` failed (1): boom")
            return ""
        if argv[:2] == ["gh", "api"] and "--slurp" in argv:
            return json.dumps([self.open_prs])
        if argv[:4] == ["gh", "api", "-X", "POST"] and argv[4].endswith("/pulls"):
            self.next_number += 1
            return json.dumps({"number": self.next_number})
        if argv[:3] == ["beamtalk", "deps", "update"]:
            lock = self.project / "beamtalk.lock"
            lock.write_text(lock.read_text() + f"# refreshed {argv[3]}\n")
        return ""

    def commands(self, prefix):
        return [c for c in self.calls if c[: len(prefix)] == prefix]


def pr(number, branch, repo="acme/app"):
    return {"number": number, "head": {"ref": branch, "repo": {"full_name": repo}}}


def outdated_row(name, pinned, latest):
    return {"name": name, "source": "registry", "pinned": pinned, "latest": latest, "status": "outdated"}


class Fixture(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.project = Path(self.tmp)
        (self.project / "beamtalk.toml").write_text(MANIFEST)
        (self.project / "beamtalk.lock").write_text("# lock\n")
        self.log = []

    def go(self, report, runner, dry_run=False):
        return bump.run(report, runner, "acme/app", "main", str(self.project), dry_run, self.log.append)


class EditManifest(unittest.TestCase):
    def test_changes_only_the_named_pin_in_dependencies(self):
        out = bump.edit_manifest(MANIFEST, "yaml", "0.3.0")
        self.assertIn('yaml = "0.3.0"  # keep', out)
        self.assertIn('# yaml = "9.9.9"', out)  # a comment line is untouched
        self.assertEqual(out.replace('"0.3.0"  # keep', '"0.2.0"  # keep'), MANIFEST)

    def test_pins_stay_exact(self):
        for bad in ["^0.3.0", ">=0.3.0", "0.3", "0.3.x", "*", "", "01.0.0"]:
            with self.assertRaises(bump.BumpError, msg=bad):
                bump.edit_manifest(MANIFEST, "yaml", bad)

    def test_refuses_a_git_dependency_or_a_missing_one(self):
        for name in ["git_dep", "nope"]:
            with self.assertRaises(bump.BumpError):
                bump.edit_manifest(MANIFEST, name, "1.0.1")

    def test_keeps_crlf_line_endings(self):
        crlf = MANIFEST.replace("\n", "\r\n")
        self.assertIn('json = "1.0.1"\r\n', bump.edit_manifest(crlf, "json", "1.0.1"))


class Plan(unittest.TestCase):
    dep = {"name": "yaml", "pinned": "0.2.0", "latest": "0.10.0"}

    def test_opens_when_nothing_is_open(self):
        self.assertEqual(bump.plan(self.dep, []), ("open", None, []))

    def test_skips_when_a_bump_for_that_version_or_a_newer_one_is_open(self):
        for branch in ["deps/yaml-0.10.0", "deps/yaml-0.11.0"]:
            action, _, _ = bump.plan(self.dep, [{"number": 7, "branch": branch}])
            self.assertEqual(action, "skip", branch)

    def test_older_bump_is_superseded_numerically_not_lexically(self):
        old = {"number": 7, "branch": "deps/yaml-0.9.1"}  # "0.9.1" > "0.10.0" lexically
        self.assertEqual(bump.plan(self.dep, [old]), ("open", None, [old]))

    def test_other_dependencies_and_branches_are_ignored(self):
        prs = [{"number": 1, "branch": "deps/json-9.0.0"}, {"number": 2, "branch": "feature/yaml-0.10.0"}]
        self.assertEqual(bump.plan(self.dep, prs), ("open", None, []))


class Run(Fixture):
    def test_opens_one_pr_per_outdated_dependency(self):
        runner = FakeRunner(self.project)
        report = [outdated_row("json", "1.0.0", "1.1.0"), outdated_row("yaml", "0.2.0", "0.3.0"),
                  {"name": "git_dep", "source": "git", "pinned": None, "latest": None, "status": "not_checked"},
                  {"name": "ok", "source": "registry", "pinned": "1.0.0", "latest": "1.0.0", "status": "up_to_date"}]
        self.assertEqual(self.go(report, runner), 0)
        updates = [c[3] for c in runner.commands(["beamtalk", "deps", "update"])]
        self.assertEqual(updates, ["json", "yaml"])
        heads = [a for c in runner.commands(["gh", "api", "-X", "POST"]) for a in c if a.startswith("head=")]
        self.assertEqual(heads, ["head=deps/json-1.1.0", "head=deps/yaml-0.3.0"])
        bases = {a for c in runner.commands(["gh", "api", "-X", "POST"]) for a in c if a.startswith("base=")}
        self.assertEqual(bases, {"base=main"})

    def test_each_branch_starts_from_the_base_and_commits_manifest_and_lock(self):
        runner = FakeRunner(self.project)
        self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner)
        self.assertEqual(
            runner.commands(["git", "checkout", "-q", "-B"])[0],
            ["git", "checkout", "-q", "-B", "deps/yaml-0.3.0", "origin/main"],
        )
        self.assertEqual(runner.commands(["git", "add"])[0], ["git", "add", "--", "beamtalk.toml", "beamtalk.lock"])
        self.assertEqual(runner.commands(["git", "push"])[0], ["git", "push", "--force", "origin", "deps/yaml-0.3.0"])
        # The fixture project was really edited, and the fake `deps update` ran after the edit.
        self.assertIn('yaml = "0.3.0"', (self.project / "beamtalk.toml").read_text())
        self.assertIn("# refreshed yaml", (self.project / "beamtalk.lock").read_text())

    def test_never_merges_or_approves(self):
        runner = FakeRunner(self.project)
        self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner)
        for call in runner.calls:
            for arg in call:
                if arg.startswith(("body=", "title=")):
                    continue  # prose, not a command
                for forbidden in ["merge", "approve", "reviews", "auto_merge"]:
                    self.assertNotIn(forbidden, arg, call)

    def test_skips_a_dependency_with_an_open_bump_pr(self):
        runner = FakeRunner(self.project, open_prs=[pr(5, "deps/yaml-0.3.0")])
        self.assertEqual(self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner), 0)
        self.assertEqual(runner.commands(["gh", "api", "-X", "POST"]), [])
        self.assertEqual(runner.commands(["git", "push"]), [])
        self.assertIn("skip yaml 0.3.0", self.log[0])

    def test_closes_an_older_bump_pr_when_opening_a_newer_one(self):
        runner = FakeRunner(self.project, open_prs=[pr(5, "deps/yaml-0.2.5"), pr(6, "deps/json-1.0.1")])
        self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner)
        closed = [c[4] for c in runner.commands(["gh", "api", "-X", "PATCH"])]
        self.assertEqual(closed, ["repos/acme/app/pulls/5"])  # json's PR is left alone
        comment = runner.commands(["gh", "api", "-X", "POST", "repos/acme/app/issues/5/comments"])
        self.assertIn("Superseded by #101", comment[0][-1])
        self.assertEqual(
            runner.commands(["gh", "api", "-X", "DELETE"])[0][-1],
            "repos/acme/app/git/refs/heads/deps/yaml-0.2.5",
        )
        # the new PR is opened before the old one is closed
        verbs = [(c[3], c[4]) for c in runner.calls if c[:3] == ["gh", "api", "-X"]]
        opened = verbs.index(("POST", "repos/acme/app/pulls"))
        self.assertLess(opened, verbs.index(("PATCH", "repos/acme/app/pulls/5")))

    def test_skip_path_still_closes_an_older_pr_so_a_failed_cleanup_heals(self):
        # The previous run opened #6 (0.3.0) but died before closing #5 (0.2.5).
        runner = FakeRunner(self.project, open_prs=[pr(5, "deps/yaml-0.2.5"), pr(6, "deps/yaml-0.3.0")])
        self.assertEqual(self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner), 0)
        self.assertEqual(runner.commands(["gh", "api", "-X", "POST", "repos/acme/app/pulls"]), [])
        self.assertEqual([c[4] for c in runner.commands(["gh", "api", "-X", "PATCH"])], ["repos/acme/app/pulls/5"])
        comment = runner.commands(["gh", "api", "-X", "POST", "repos/acme/app/issues/5/comments"])
        self.assertIn("PR #6", comment[0][-1])

    def test_dry_run_skip_path_closes_nothing(self):
        runner = FakeRunner(self.project, open_prs=[pr(5, "deps/yaml-0.2.5"), pr(6, "deps/yaml-0.3.0")])
        self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner, dry_run=True)
        self.assertEqual(runner.commands(["gh", "api", "-X"]), [])

    def test_a_pr_from_a_fork_is_not_a_bump_pr(self):
        runner = FakeRunner(self.project, open_prs=[pr(5, "deps/yaml-0.3.0", repo="stranger/app")])
        self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner)
        self.assertEqual(len(runner.commands(["gh", "api", "-X", "POST", "repos/acme/app/pulls"])), 1)

    def test_one_failure_does_not_stop_the_others_but_fails_the_run(self):
        runner = FakeRunner(self.project, fail_on="json")
        report = [outdated_row("json", "1.0.0", "1.1.0"), outdated_row("yaml", "0.2.0", "0.3.0")]
        self.assertEqual(self.go(report, runner), 1)
        self.assertTrue(any("error: json" in line for line in self.log))
        heads = [a for c in runner.commands(["gh", "api", "-X", "POST"]) for a in c if a.startswith("head=")]
        self.assertEqual(heads, ["head=deps/yaml-0.3.0"])
        # the checkout is put back on the base after every dependency
        self.assertEqual(len(runner.commands(["git", "checkout", "-q", "--detach", "origin/main"])), 2)

    def test_nothing_outdated_makes_no_calls(self):
        runner = FakeRunner(self.project)
        self.assertEqual(self.go([], runner), 0)
        self.assertEqual(runner.calls, [])

    def test_a_malformed_latest_version_is_refused_before_anything_runs(self):
        runner = FakeRunner(self.project)
        self.assertEqual(self.go([outdated_row("yaml", "0.2.0", "^0.3.0")], runner), 1)
        self.assertEqual(runner.calls, [])

    def test_dry_run_changes_nothing(self):
        runner = FakeRunner(self.project)
        self.assertEqual(self.go([outdated_row("yaml", "0.2.0", "0.3.0")], runner, dry_run=True), 0)
        self.assertEqual(runner.commands(["git"]), [])
        self.assertEqual((self.project / "beamtalk.toml").read_text(), MANIFEST)
        self.assertIn("would open deps/yaml-0.3.0", self.log[0])


BINARY = ROOT / "target/debug/beamtalk"


@unittest.skipUnless(BINARY.exists(), "beamtalk is not built (cargo build -p beamtalk-cli)")
class AgainstTheRealCli(Fixture):
    """`deps outdated` against a fixture registry, feeding the script."""

    def test_report_from_a_fixture_registry_drives_the_script(self):
        index = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, index, True)
        (index / "packages").mkdir()
        for name, versions in {"json": ["1.0.0"], "yaml": ["0.2.0", "0.3.0"]}.items():
            body = f'name = "{name}"\n' + "".join(
                f'\n[[versions]]\nversion = "{v}"\ngit = "https://example.invalid/{name}.git"\n' for v in versions
            )
            (index / "packages" / f"{name}.toml").write_text(body)
        manifest = MANIFEST.replace("https://example.invalid/registry", str(index))
        (self.project / "beamtalk.toml").write_text(manifest)
        env = {**os.environ, "BEAMTALK_REGISTRY": str(index)}
        out = subprocess.run([str(BINARY), "deps", "outdated", "--format", "json"], cwd=self.project,
                             capture_output=True, text=True, env=env)
        self.assertEqual(out.returncode, 0, out.stderr)
        report = json.loads(out.stdout)
        check = subprocess.run([str(BINARY), "deps", "outdated", "--check"], cwd=self.project,
                               capture_output=True, text=True, env=env)
        self.assertEqual(check.returncode, 3, check.stderr)
        runner = FakeRunner(self.project)
        self.assertEqual(self.go(report, runner), 0)
        heads = [a for c in runner.commands(["gh", "api", "-X", "POST"]) for a in c if a.startswith("head=")]
        self.assertEqual(heads, ["head=deps/yaml-0.3.0"])


class Workflow(unittest.TestCase):
    def setUp(self):
        self.text = WORKFLOW.read_text()
        self.doc = yaml.safe_load(self.text)

    def test_is_reusable_and_asks_for_write_permissions(self):
        on = self.doc.get("on", self.doc.get(True))
        self.assertIn("workflow_call", on)
        self.assertEqual(self.doc["permissions"], {"contents": "write", "pull-requests": "write"})

    def test_third_party_actions_are_pinned_to_shas(self):
        import re
        uses = [s["uses"] for s in self.doc["jobs"]["bump"]["steps"] if "uses" in s]
        self.assertTrue(uses)
        for u in uses:
            self.assertRegex(u, r"@[0-9a-f]{40}$", u)

    def test_inputs_reach_the_shell_only_through_env(self):
        for step in self.doc["jobs"]["bump"]["steps"]:
            run = step.get("run", "")
            self.assertNotIn("${{", run, step.get("name"))

    def test_never_merges(self):
        for word in ["gh pr merge", "auto_merge", "--auto", "/merge"]:
            self.assertNotIn(word, self.text)

    def test_runs_the_script_this_repo_tests(self):
        self.assertIn("scripts/ci/package_deps_bump.py", self.text)
        self.assertTrue((ROOT / "scripts/ci/package_deps_bump.py").exists())
        self.assertIn("beamtalk deps outdated --format json", self.text)


if __name__ == "__main__":
    unittest.main()
