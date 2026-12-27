# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The workflows are ready for a GitHub merge queue on main (BT-5247).

DORMANT until the organization move (BT-6069): there is no merge queue, so the
`merge_group` pieces these tests pin have never run. They stay, and these tests
keep passing, so the queue can be turned on without rework.

In a merge queue every required check must also report on the queue's test
commit, which GitHub builds and announces with a `merge_group` event. These
tests pin that:

* ci.yml runs on `merge_group`, its `changes` job treats it like a push to
  main (the full Linux suite, `code` true), and an event it does not know
  fails instead of silently picking a gate set;
* ci.yml's concurrency group never cancels a merge-group run or shares a
  group with a PR run;
* claude-review-queue.yml, on `merge_group` only, reports "Claude BeamTalk
  Review" without running a review, and claude-review.yml stays
  `pull_request`-only. Two files, not one: claude-code-action refuses to run
  on a PR that edits its own workflow, and a second same-named job in
  claude-review.yml would put a skipped check of that name on every PR commit;
* every other workflow a PR starts is listed in NOT_REQUIRED with the reason
  its check cannot be a required one, so a new PR workflow has to decide.
"""

import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS = ROOT / ".github/workflows"
CI_YML = WORKFLOWS / "ci.yml"
REVIEW_YML = WORKFLOWS / "claude-review.yml"
QUEUE_YML = WORKFLOWS / "claude-review-queue.yml"
REVIEW_CHECK = "Claude BeamTalk Review"

# Workflows that run on pull_request but must never be required checks, so they
# need no merge_group trigger. A path- or label-gated workflow does not run on
# every PR, and GitHub shows a required check that never started as pending
# forever, so none of these can be required. claude-review.yml IS required:
# its merge_group counterpart is claude-review-queue.yml (see ReviewWorkflow).
NOT_REQUIRED = {
    "label-checks.yml": "label-gated (by-label.yml: the corpus tier, core-diff, `ci:uat` and the platform checks); the queue runs the corpus tier as ci.yml's test-corpus (BT-5915)",
    "dev-image.yml": "path-filtered to what the image of the tools is made from",
    "liveview-docker.yml": "path-filtered to the LiveView Dockerfile",
    "liveview-e2e.yml": "path-filtered to editors/liveview",
    "liveview.yml": "path-filtered to editors/liveview",
    "dependabot-auto.yml": "runs only for Dependabot's own PRs (actor check) to approve and enable auto-merge; never a check other PRs could wait for",
}

# Every `changes` output a push to main sets to true. `corpus` is not here: a
# merge_group run computes it from the entry's diff (CorpusGate).
FULL_GATES = ["code", "core_diff_modes", "learn", "runtime", "rust", "exec", "vscode",
              "fixture_readers"]


def load(path):
    return yaml.safe_load(path.read_text())


def triggers(doc):
    # PyYAML reads the bare key `on` as the boolean True (YAML 1.1).
    on = doc.get("on", doc.get(True))
    if isinstance(on, str):
        return {on: None}
    if isinstance(on, list):
        return {k: None for k in on}
    return on or {}


class _Ctx(dict):
    """Attribute access for evaluating a `${{ }}` expression. A missing property
    is an empty _Ctx: falsy, renders as '', and its own properties are missing
    too, as GitHub's null does."""

    def __getattr__(self, name):
        v = self.get(name, {})
        return _Ctx(v) if isinstance(v, dict) else v

    def __str__(self):
        return "" if not self else dict.__str__(self)


def evaluate(expr, **contexts):
    """Evaluate a GitHub expression built from ==, !=, &&, ||, !, contexts and
    string literals. Python's and/or return an operand, as GitHub's do."""
    body = expr.strip()
    if body.startswith("${{"):
        body = body[3:-2]
    body = body.replace("\n", " ").replace("&&", " and ").replace("||", " or ")
    body = re.sub(r"!(?!=)", " not ", body)
    env = {k: _Ctx(v) if isinstance(v, dict) else v for k, v in contexts.items()}
    env.update(true=True, false=False, null=None, always=lambda: True, hashFiles=lambda *_: "", fromJSON=json.loads,
               contains=lambda hay, needle: needle in hay, format=lambda text, *args: text.format(*args))
    return eval(body, {"__builtins__": {}}, env)  # our own workflow text, not input


def render(template, contexts):
    """Substitute every `${{ }}` in a string, as GitHub does for `group:`."""
    return re.sub(r"\$\{\{(.*?)\}\}", lambda m: str(evaluate(m.group(1), **contexts)), template)


def stage_ci_tool(root):
    """Copy what the `changes` step runs (`bt-ci`, its package and the table it reads) into `root`."""
    root = Path(root)
    (root / "scripts/ci").mkdir(parents=True, exist_ok=True)
    shutil.copy2(ROOT / "scripts/ci/bt-ci", root / "scripts/ci/bt-ci")
    shutil.copy2(ROOT / "scripts/ci/ci-table.toml", root / "scripts/ci/ci-table.toml")
    shutil.copytree(ROOT / "scripts/ci/ci_tool", root / "scripts/ci/ci_tool", dirs_exist_ok=True,
                    ignore=shutil.ignore_patterns("tests", "__pycache__"))


def gates_step(doc):
    for step in doc["jobs"]["changes"]["steps"]:
        if step.get("id") == "filter":
            return step["run"]
    raise AssertionError("ci.yml `changes` has no step with id `filter`")


class CiWorkflow(unittest.TestCase):
    def setUp(self):
        self.doc = load(CI_YML)

    def run_gates(self, event):
        """Run the `changes` job's gate script for `event`; (exit code, outputs)."""
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            out.touch()
            env = {**os.environ, "EVENT_NAME": event, "BASE_SHA": "", "GITHUB_OUTPUT": str(out)}
            # -e as GitHub runs `run:` (bash -e); cwd is a scratch dir, so a
            # PR-path `git fetch` would fail rather than touch this checkout.
            stage_ci_tool(tmp)
            proc = subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=tmp, env=env,
                                  capture_output=True, text=True, check=False)
            pairs = dict(line.split("=", 1) for line in out.read_text().splitlines() if "=" in line)
        return proc.returncode, pairs

    def test_runs_on_merge_group(self):
        self.assertIn("merge_group", triggers(self.doc))

    def test_merge_group_gets_the_full_suite_like_a_push_to_main(self):
        for event in ("merge_group", "push", "workflow_dispatch"):
            code, out = self.run_gates(event)
            self.assertEqual(code, 0, event)
            for gate in FULL_GATES:
                self.assertEqual(out.get(gate), "true", f"{event}: {gate}")
            self.assertEqual(out.get("desktop"), "false", event)

    def test_a_push_takes_no_macos_runner(self):
        # BT-6879: the pull request ran those tests; a dispatch or a queue entry runs them.
        for event, want in (("push", "false"), ("merge_group", "true"), ("workflow_dispatch", "true")):
            _, out = self.run_gates(event)
            self.assertEqual(out.get("os_dependent"), want, event)

    def test_an_unknown_event_fails_instead_of_guessing_the_gates(self):
        code, out = self.run_gates("schedule")
        self.assertNotEqual(code, 0)
        self.assertEqual(out, {})

    def test_concurrency_never_cancels_or_merges_a_merge_group_run(self):
        conc = self.doc["concurrency"]

        def ctx(event, ref, sha):
            return {"github": {"event_name": event, "ref": ref, "sha": sha, "workflow": "CI"}}

        q1 = ctx("merge_group", "refs/heads/gh-readonly-queue/main/pr-1-aaa", "sha1")
        q2 = ctx("merge_group", "refs/heads/gh-readonly-queue/main/pr-2-sha1", "sha2")
        pr = ctx("pull_request", "refs/pull/1/merge", "sha1")
        self.assertFalse(evaluate(str(conc["cancel-in-progress"]), **q1))
        self.assertTrue(evaluate(str(conc["cancel-in-progress"]), **pr))
        self.assertNotEqual(render(conc["group"], q1), render(conc["group"], q2))
        self.assertNotEqual(render(conc["group"], q1), render(conc["group"], pr))


class NewestMergeOnMain(unittest.TestCase):
    """Pushes to main: a running run finishes, only the newest waiting one is kept (2026-12-23)."""

    # Every workflow a push to main starts that builds or tests (docs.yml deploys the site).
    TESTED = ("ci.yml", "corpus.yml", "full-env.yml", "ci-platforms.yml", "liveview.yml", "liveview-e2e.yml", "edge.yml",
              "dev-image.yml")

    def test_every_workflow_a_push_to_main_starts_is_listed(self):
        started = {
            p.name for p in WORKFLOWS.glob("*.yml")
            if "main" in ((triggers(yaml.safe_load(p.read_text())).get("push") or {}).get("branches") or [])
        }
        self.assertEqual(started - {"docs.yml", "docs-checks.yml"}, set(self.TESTED))

    def test_pushes_share_a_group_that_never_cancels_and_nothing_else_is_in_it(self):
        def ctx(event, ref, sha, attempt=1):
            return {"github": {"event_name": event, "ref": ref, "sha": sha, "run_id": sha, "workflow": "W",
                               "run_attempt": attempt,
                               "event": {"action": "", "label": {"name": ""}}}}

        for name in self.TESTED:
            conc = yaml.safe_load((WORKFLOWS / name).read_text())["concurrency"]
            first, second = ctx("push", "refs/heads/main", "s1"), ctx("push", "refs/heads/main", "s2")
            with self.subTest(name):
                self.assertEqual(render(conc["group"], first), render(conc["group"], second))
                cancel = conc["cancel-in-progress"]
                self.assertFalse(cancel if isinstance(cancel, bool) else evaluate(str(cancel), **first))
                pr = ctx("pull_request", "refs/pull/1/merge", "s1")
                self.assertNotEqual(render(conc["group"], first), render(conc["group"], pr))
                # A re-run of an old push must not take the place of the newest waiting merge.
                rerun = ctx("push", "refs/heads/main", "s1", attempt=2)
                self.assertNotEqual(render(conc["group"], first), render(conc["group"], rerun))
                if name != "ci-platforms.yml":  # by-label.yml calls platform-checks.yml itself
                    # A re-run of a pull request's run still gives way to a new push to it.
                    self.assertEqual(render(conc["group"], pr),
                                     render(conc["group"], ctx("pull_request", "refs/pull/1/merge", "s2", attempt=2)))
                if name in ("ci.yml", "corpus.yml", "full-env.yml"):
                    # A dispatch tests a replaced commit: no push may replace it.
                    dispatch = ctx("workflow_dispatch", "refs/heads/main", "s1")
                    self.assertNotEqual(render(conc["group"], first), render(conc["group"], dispatch))


    def test_a_rolling_publish_first_checks_that_it_is_not_older(self):
        for name, tag in (("edge.yml", "edge"), ("nightly.yml", "nightly")):
            with self.subTest(name):
                text = (WORKFLOWS / name).read_text()
                check = f'rolling-not-older --repo "${{GITHUB_REPOSITORY}}" --tag {tag} --sha "${{GITHUB_SHA}}"\n'
                publish = f'publish-rolling-release.sh {tag} "${{GITHUB_SHA}}"'
                self.assertEqual((text.count(check), text.count(publish)), (1, 1))
                self.assertLess(text.index(check), text.index(publish))

    def test_a_rolling_publish_first_checks_that_the_tag_can_move(self):
        check = 'tag-can-move --repo "${GITHUB_REPOSITORY}" --tag %s --sha "${GITHUB_SHA}"'
        nightly = (WORKFLOWS / "nightly.yml").read_text()
        # Red, not a notice: no other run publishes that night.
        self.assertLess(nightly.index(check % "nightly" + "\n"), nightly.index("publish-rolling-release.sh nightly"))

        jobs = yaml.safe_load((WORKFLOWS / "edge.yml").read_text())["jobs"]
        steps = jobs["edge"]["steps"]
        at, = (i for i, s in enumerate(steps) if s.get("id") == "tag")
        self.assertIn(check % "edge" + " --superseded-ok", steps[at]["run"])
        self.assertLess(steps[at]["run"].index("hold-workflow-files"), steps[at]["run"].index("tag-can-move"))
        # What a superseded run skips: the publish, the payload and with it the dispatch.
        after = steps[at + 1:]
        self.assertEqual([s["if"] for s in after], ["steps.tag.outputs.can-move == 'true'"] * 2)
        self.assertIn("publish-rolling-release.sh", after[0]["run"])
        self.assertIn("needs.edge.outputs.payload != ''", jobs["notify-uat"]["if"])

    def test_the_nightly_holds_its_workflow_files_from_the_start(self):
        jobs = yaml.safe_load((WORKFLOWS / "nightly.yml").read_text())["jobs"]
        last = jobs["check-activity"]["steps"][-1]
        self.assertIn('hold-workflow-files --repo "${GITHUB_REPOSITORY}" --tag nightly --sha "${GITHUB_SHA}"', last["run"])
        self.assertIn("github.ref == 'refs/heads/main'", last["if"])
        self.assertIs(last["continue-on-error"], True)
        self.assertNotIn("needs", jobs["check-activity"])
        # Who may write to the repository, and nobody else.
        writers = {name for name, job in jobs.items() if (job.get("permissions") or {}).get("contents") == "write"}
        self.assertEqual(writers, {"check-activity", "publish-nightly", "liveview-ide", "vscode-extension"})

    def test_a_nightly_on_main_runs_to_its_end_and_adds_only_to_its_own_release(self):
        nightly = yaml.safe_load((WORKFLOWS / "nightly.yml").read_text())
        conc = nightly["concurrency"]
        def ctx(ref, attempt):
            return {"github": {"ref": ref, "workflow": "Nightly", "run_attempt": attempt}}

        main, rerun = ctx("refs/heads/main", 1), ctx("refs/heads/main", 2)
        self.assertEqual(render(conc["group"], main), render(conc["group"], rerun))
        self.assertFalse(evaluate(str(conc["cancel-in-progress"]), **main))
        self.assertTrue(evaluate(str(conc["cancel-in-progress"]), **ctx("refs/heads/b", 1)))

        payload = next(s["run"] for s in nightly["jobs"]["notify-uat"]["steps"] if s.get("id") == "uat")
        self.assertIn("--tag nightly --sha \"${GITHUB_SHA}\" --same", payload)
        self.assertLess(payload.index("--same"), payload.index("uat-dispatch-payload.sh"))

        for name, job in (("liveview-release.yml", "build"), ("release-vscode.yml", "attach-vscode")):
            with self.subTest(name):
                steps = yaml.safe_load((WORKFLOWS / name).read_text())["jobs"][job]["steps"]
                guard, = (i for i, s in enumerate(steps) if s.get("run", "").endswith(" rolling"))
                check, = (i for i, s in enumerate(steps) if "--same" in s.get("run", ""))
                upload, = (i for i, s in enumerate(steps) if "gh release upload" in s.get("run", ""))
                self.assertLess(guard, check)
                self.assertLess(check, upload)
                for i in (guard, check):
                    self.assertIn("inputs.rolling", steps[i]["if"])

    def test_the_nightly_extras_hold_nothing_back_and_cannot_pass_for_a_release(self):
        jobs = yaml.safe_load((WORKFLOWS / "nightly.yml").read_text())["jobs"]
        extras = ["liveview-ide", "vscode-extension", "ide-image"]
        # Only the dispatch waits for them, and it runs whether or not they succeed.
        for name, job in jobs.items():
            needs = job.get("needs", [])
            waits = set(extras) & set([needs] if isinstance(needs, str) else needs)
            self.assertEqual(waits, set(extras) if name == "notify-uat" else set(), name)
        self.assertIn("!cancelled()", jobs["notify-uat"]["if"])
        self.assertNotIn("ide-image", jobs["notify-uat"]["if"])
        payload = next(s for s in jobs["notify-uat"]["steps"] if s.get("id") == "uat")
        self.assertEqual(payload["env"]["IDE_IMAGE"], "${{ needs.ide-image.outputs.image }}")
        for name in extras:
            self.assertEqual(jobs[name]["needs"], "publish-nightly")
            self.assertIn("github.ref == 'refs/heads/main'", jobs[name]["if"])
            self.assertNotIn("publish", jobs[name]["with"])
            self.assertNotIn("secrets", jobs[name])
        self.assertEqual(jobs["ide-image"]["with"]["tag_prefix"], "nightly")

        # The guard comes before the login, build and push of a nightly image.
        doc = yaml.safe_load((WORKFLOWS / "liveview-docker.yml").read_text())
        steps = doc["jobs"]["docker"]["steps"]
        guard, = (i for i, s in enumerate(steps) if s.get("run", "").endswith(" rolling"))
        self.assertIn("inputs.tag_prefix == 'nightly'", steps[guard]["if"])
        self.assertLess(guard, min(i for i, s in enumerate(steps) if "docker " in s.get("run", "")))
        prune, = (s for s in steps if "prune-nightly-images" in s.get("run", ""))
        self.assertIs(prune["continue-on-error"], True)
        self.assertIn("inputs.tag_prefix == 'nightly'", prune["if"])

    def test_edge_publishes_one_at_a_time_and_nothing_older(self):
        job = yaml.safe_load((WORKFLOWS / "edge.yml").read_text())["jobs"]["edge"]
        conc = job["concurrency"]
        self.assertIs(conc["cancel-in-progress"], False)
        runs = [{"github": {"ref": "refs/heads/main", "sha": sha, "run_attempt": n}} for sha, n in (("s1", 1), ("s2", 2))]
        self.assertEqual(*(render(conc["group"], run) for run in runs))
        branch = {"github": {"ref": "refs/heads/b", "sha": "s1", "run_attempt": 1}}
        self.assertNotEqual(render(conc["group"], runs[0]), render(conc["group"], branch))
        # What reads the release runs in the queue too: the dispatch only sends what this job built.
        self.assertIn("uat-dispatch-payload.sh", job["steps"][-1]["run"])
        text = (WORKFLOWS / "edge.yml").read_text()
        self.assertEqual(text.count("scripts/ci/uat-dispatch-payload.sh"), 1)
        self.assertIn("client-payload: ${{ needs.edge.outputs.payload }}", text)


class CorpusGate(unittest.TestCase):
    """The merge queue runs the corpus tier from corpus-gate.sh (BT-5915)."""

    def setUp(self):
        self.doc = load(CI_YML)

    def gates(self, base_file, head_file):
        """Run the gate script as a merge_group event over a two-commit repo whose
        head commit adds `head_file`; return the `corpus` output ('' if unset)."""
        git = ["git", "-c", "user.email=t@t", "-c", "user.name=t", "-c", "commit.gpgsign=false"]
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            origin, work = tmp / "origin", tmp / "work"
            origin.mkdir()
            (origin / base_file).parent.mkdir(parents=True, exist_ok=True)
            (origin / base_file).write_text("a")
            subprocess.run(["git", "init", "-q", "-b", "main"], cwd=origin, check=True)
            subprocess.run(["git", "config", "uploadpack.allowAnySHA1InWant", "true"], cwd=origin, check=True)
            subprocess.run([*git, "add", "-A"], cwd=origin, check=True)
            subprocess.run([*git, "commit", "-qm", "base"], cwd=origin, check=True)
            base = subprocess.run(["git", "rev-parse", "HEAD"], cwd=origin, capture_output=True, text=True,
                                  check=True).stdout.strip()
            (origin / head_file).parent.mkdir(parents=True, exist_ok=True)
            (origin / head_file).write_text("b")
            subprocess.run([*git, "add", "-A"], cwd=origin, check=True)
            subprocess.run([*git, "commit", "-qm", "head"], cwd=origin, check=True)
            subprocess.run(["git", "clone", "-q", f"file://{origin}", str(work)], check=True)
            # The real script runs from the repo root: give it the gate script.
            (work / "scripts/ci").mkdir(parents=True)
            (work / "scripts/ci/corpus-gate.sh").write_text((ROOT / "scripts/ci/corpus-gate.sh").read_text())
            (work / "scripts/ci/corpus-gate.sh").chmod(0o755)
            out = tmp / "out"
            out.touch()
            env = {**os.environ, "EVENT_NAME": "merge_group", "BASE_SHA": "", "QUEUE_BASE_SHA": base,
                   "GITHUB_OUTPUT": str(out)}
            stage_ci_tool(work)
            proc = subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=work, env=env,
                                  capture_output=True, text=True, check=False)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            pairs = dict(line.split("=", 1) for line in out.read_text().splitlines() if "=" in line)
        return pairs.get("corpus", "")

    def test_a_queue_entry_touching_the_compiler_runs_the_tier(self):
        self.assertEqual(self.gates("README.md", "crates/beamtalk-core/src/x.rs"), "true")
        self.assertEqual(self.gates("README.md", "stdlib/src/X.bt"), "true")

    def test_a_queue_entry_the_gate_does_not_match_skips_the_tier(self):
        self.assertEqual(self.gates("README.md", "docs/x.md"), "false")
        self.assertEqual(self.gates("README.md", "crates/beamtalk-lsp/src/x.rs"), "false")

    def test_an_unreadable_diff_fails_closed(self):
        # No origin in a scratch dir: the fetch fails, and the tier must run.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            out.touch()
            env = {**os.environ, "EVENT_NAME": "merge_group", "BASE_SHA": "", "QUEUE_BASE_SHA": "0" * 40,
                   "GITHUB_OUTPUT": str(out)}
            stage_ci_tool(tmp)
            subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=tmp, env=env,
                           capture_output=True, text=True, check=True)
            self.assertIn("corpus=true", out.read_text())

    def test_push_and_dispatch_set_corpus_true(self):
        for event in ("push", "workflow_dispatch"):
            with tempfile.TemporaryDirectory() as tmp:
                out = Path(tmp) / "out"
                out.touch()
                env = {**os.environ, "EVENT_NAME": event, "BASE_SHA": "", "GITHUB_OUTPUT": str(out)}
                stage_ci_tool(tmp)
                subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=tmp, env=env,
                               capture_output=True, text=True, check=True)
                self.assertIn("corpus=true", out.read_text(), event)

    def test_the_job_runs_only_in_the_queue_on_the_gate_and_ci_ok_needs_it(self):
        job = self.doc["jobs"]["test-corpus"]
        self.assertIn("github.event_name == 'merge_group'", job["if"])
        self.assertIn("needs.changes.outputs.corpus == 'true'", job["if"])
        self.assertIn("test-corpus", self.doc["jobs"]["ci-ok"]["needs"])

    def test_both_workflows_run_the_same_composite_action(self):
        for doc in (self.doc, load(WORKFLOWS / "corpus.yml")):
            steps = doc["jobs"]["test-corpus"]["steps"]
            self.assertIn("./.github/actions/corpus-tier", [s.get("uses") for s in steps])


def jobs_named(name):
    """(workflow file, job) for every job in .github/workflows called `name`."""
    for path in sorted(WORKFLOWS.glob("*.yml")):
        for job in (load(path).get("jobs") or {}).values():
            if job.get("name") == name:
                yield path.name, job


class PullRequestBase(unittest.TestCase):
    """A `pull_request` run diffs against the merge commit's first parent (BT-6070).

    `pull_request.base.sha` is main's tip when the PR was opened and can lag
    current main, but the checked-out merge commit is built on current main, so
    diffing against `base.sha` also lists what main gained since. The gates must
    see only the PR's own change.
    """

    GIT = ["git", "-c", "user.email=t@t", "-c", "user.name=t", "-c", "commit.gpgsign=false"]

    def setUp(self):
        self.doc = load(CI_YML)

    def git(self, cwd, *args):
        return subprocess.run([*self.GIT, *args], cwd=cwd, check=True, capture_output=True,
                              text=True).stdout.strip()

    def commit_file(self, repo, name, text):
        (repo / name).parent.mkdir(parents=True, exist_ok=True)
        (repo / name).write_text(text)
        self.git(repo, "add", "-A")
        self.git(repo, "commit", "-qm", f"add {name}")

    def run_pr(self, pr_files, main_gained, deep_origin=True):
        """Build main (lagging base `b0`, then `main_gained` files), a PR branch off
        `b0` adding `pr_files`, and their merge commit; check the merge commit out at
        depth 1 as actions/checkout does and run the gate script with BASE_SHA = b0.
        Returns (exit code, outputs, base, first_parent)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            origin, work = tmp / "origin", tmp / "work"
            origin.mkdir()
            self.git(origin, "init", "-q", "-b", "main")
            self.git(origin, "config", "uploadpack.allowAnySHA1InWant", "true")
            self.commit_file(origin, "README.md", "a")
            base = self.git(origin, "rev-parse", "HEAD")
            self.git(origin, "checkout", "-q", "-b", "pr")
            for name in pr_files:
                self.commit_file(origin, name, "pr")
            self.git(origin, "checkout", "-q", "main")
            for name in main_gained:
                self.commit_file(origin, name, "main")
            first_parent = self.git(origin, "rev-parse", "HEAD")
            self.git(origin, "merge", "-q", "--no-ff", "-m", "merge", "pr")
            merge = self.git(origin, "rev-parse", "HEAD")
            self.git(tmp, "init", "-q", str(work))
            self.git(work, "remote", "add", "origin", f"file://{origin}")
            self.git(work, "fetch", "-q", "--depth=1", "origin", merge)
            self.git(work, "checkout", "-q", "--detach", "FETCH_HEAD")
            (work / ".github/workflows").mkdir(parents=True)
            (work / ".github/workflows/ci.yml").write_text(CI_YML.read_text())
            out = tmp / "out"
            out.touch()
            env = {**os.environ, "EVENT_NAME": "pull_request", "BASE_SHA": base, "GITHUB_OUTPUT": str(out)}
            stage_ci_tool(work)
            proc = subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=work, env=env,
                                  capture_output=True, text=True, check=False)
            pairs = dict(line.split("=", 1) for line in out.read_text().splitlines() if "=" in line)
            return proc.returncode, pairs, base, first_parent, proc.stderr

    def test_a_docs_only_pr_does_not_run_code_jobs_when_the_base_lags_main(self):
        # main gained a Rust file and a runtime file since the PR's recorded base.
        code, out, base, parent, err = self.run_pr(
            ["docs/ADR/0159.md"], ["crates/beamtalk-core/src/x.rs", "runtime/apps/a/src/a.erl"])
        self.assertEqual(code, 0, err)
        self.assertNotEqual(base, parent, "the scenario must have a lagging base")
        for gate in ("code", "desktop", "core_diff_modes", "learn", "runtime", "rust", "exec",
                     "vscode", "fixture_readers", "os_dependent", "corpus"):
            self.assertEqual(out.get(gate), "false", gate)

    def test_a_pr_that_changes_code_still_runs_code_jobs_when_the_base_lags_main(self):
        code, out, _, _, err = self.run_pr(["crates/beamtalk-core/src/y.rs"], ["docs/other.md"])
        self.assertEqual(code, 0, err)
        self.assertEqual(out.get("code"), "true")
        self.assertEqual(out.get("rust"), "true")
        self.assertEqual(out.get("runtime"), "false")

    def test_the_path_gates_follow_the_prs_files_not_mains(self):
        # main moved runtime/; the PR touches only the VS Code extension.
        _, out, _, _, _ = self.run_pr(["editors/vscode/src/x.ts"], ["runtime/apps/a/src/a.erl"])
        self.assertEqual(out.get("vscode"), "true")
        self.assertEqual(out.get("runtime"), "false")

    def test_the_changes_job_and_core_diff_no_longer_read_the_event_base_sha(self):
        # The expression, not the prose: comments explain why it is gone.
        expr = "github.event.pull_request.base"
        self.assertNotIn(expr, yaml.safe_dump(self.doc["jobs"]["changes"]["steps"]))
        self.assertNotIn(expr, (WORKFLOWS / "core-diff.yml").read_text())

    def test_an_unresolvable_base_fails_safe_with_every_gate_true(self):
        # A checkout with no origin and no parent: the deepen fails, so run everything.
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "out"
            out.touch()
            env = {**os.environ, "EVENT_NAME": "pull_request", "BASE_SHA": "", "GITHUB_OUTPUT": str(out)}
            self.git(tmp, "init", "-q", "-b", "main", ".")
            self.git(tmp, "commit", "-q", "--allow-empty", "-m", "only")
            stage_ci_tool(tmp)
            proc = subprocess.run(["bash", "-e", "-c", gates_step(self.doc)], cwd=tmp, env=env,
                                  capture_output=True, text=True, check=False)
            pairs = dict(line.split("=", 1) for line in out.read_text().splitlines() if "=" in line)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for gate in FULL_GATES + ["desktop"]:
            self.assertEqual(pairs.get(gate), "true", gate)


class ReviewWorkflow(unittest.TestCase):
    def setUp(self):
        self.review = load(REVIEW_YML)
        self.queue = load(QUEUE_YML)

    def test_the_review_runs_on_pull_request_only(self):
        self.assertEqual(set(triggers(self.review)), {"pull_request"})

    def test_the_queue_workflow_runs_on_merge_group_only(self):
        self.assertEqual(set(triggers(self.queue)), {"merge_group"})

    def test_exactly_two_jobs_report_the_check_one_per_event(self):
        named = sorted(f for f, _ in jobs_named(REVIEW_CHECK))
        self.assertEqual(named, ["claude-review-queue.yml", "claude-review.yml"])

    def test_merge_group_reports_a_pass_without_a_review(self):
        (job,) = [j for f, j in jobs_named(REVIEW_CHECK) if f == QUEUE_YML.name]
        self.assertNotIn("if", job, "a skipped job may not count as the required check")
        self.assertEqual(job.get("permissions"), {})
        self.assertEqual(self.queue.get("permissions"), {})
        self.assertTrue(job["steps"])
        for step in job["steps"]:
            self.assertIn("run", step, step)
            self.assertNotIn("uses", step, step)
            self.assertNotIn("if", step, step)
            text = yaml.safe_dump(step)
            self.assertNotIn("secrets.", text)
            self.assertNotIn("exit", text)

    def test_queue_concurrency_never_cancels_or_merges_entries(self):
        conc = self.queue["concurrency"]
        q1 = {"github": {"event_name": "merge_group", "sha": "a"}}
        q2 = {"github": {"event_name": "merge_group", "sha": "b"}}
        self.assertNotEqual(render(conc["group"], q1), render(conc["group"], q2))
        self.assertFalse(evaluate(str(conc["cancel-in-progress"]), **q1))


class Inventory(unittest.TestCase):
    def test_every_pull_request_workflow_reports_on_merge_group_or_is_not_required(self):
        for path in sorted(WORKFLOWS.glob("*.yml")):
            on = triggers(load(path))
            if "pull_request" not in on:
                continue
            if path.name in NOT_REQUIRED:
                self.assertNotIn("merge_group", on, f"{path.name} is listed as not required")
            elif path == REVIEW_YML:
                continue  # claude-review-queue.yml reports its check (ReviewWorkflow)
            else:
                self.assertIn("merge_group", on, f"{path.name}: add merge_group or list it in NOT_REQUIRED")

    def test_not_required_lists_only_existing_pull_request_workflows(self):
        for name in NOT_REQUIRED:
            path = WORKFLOWS / name
            self.assertTrue(path.exists(), name)
            self.assertIn("pull_request", triggers(load(path)), name)


class LabelChecks(unittest.TestCase):
    """label-checks.yml starts what by-label.yml lists, and a label starts only its own checks."""

    LABELS = ["ci:corpus", "ci:core-diff", "core-diff:enforce", "ci:uat", "ci:all-platforms"]

    def setUp(self):
        self.outer = load(WORKFLOWS / "label-checks.yml")["jobs"]["by-label"]
        self.inner = load(WORKFLOWS / "by-label.yml")["jobs"]

    def started(self, action, labels, added=""):
        event = {"action": action, "label": {"name": added}, "pull_request": {"labels": labels}}

        def holds(job):
            text = job["if"].replace("github.event.pull_request.labels.*.name", "github.event.pull_request.labels")
            return bool(evaluate(text, github={"event": event}))

        inner = sorted(name for name, job in self.inner.items() if holds(job))
        self.assertEqual(holds(self.outer), bool(inner), "label-checks.yml and by-label.yml disagree")
        return inner

    def test_each_label_starts_its_own_checks_only(self):
        wanted = dict(zip(self.LABELS, (["corpus"], ["core-diff"], ["core-diff"], ["full-env", "uat"],
                                        ["platforms"])))
        for label, jobs in wanted.items():
            with self.subTest(label):
                self.assertEqual(self.started("synchronize", [label, "bug"]), jobs)
                self.assertEqual(self.started("labeled", self.LABELS, added=label), jobs)
        self.assertEqual(sorted(self.inner), sorted({j for jobs in wanted.values() for j in jobs}))

    def test_a_push_starts_every_label_and_another_label_nothing(self):
        self.assertEqual(self.started("synchronize", self.LABELS), sorted(self.inner))
        self.assertEqual(self.started("labeled", [*self.LABELS, "bug"], added="bug"), [])
        self.assertEqual(self.started("opened", []), [])

    def test_the_called_workflows_cancel_their_own_superseded_run_and_no_other(self):
        github = {"event_name": "pull_request", "ref": "refs/pull/1/merge", "sha": "s1", "run_id": "r1",
                  "workflow": "Label checks", "run_attempt": 1}
        groups = {}
        for name, job in self.inner.items():
            conc = job.get("concurrency") or load(WORKFLOWS / Path(job["uses"]).name)["concurrency"]
            cancel = conc["cancel-in-progress"]
            self.assertTrue(cancel if isinstance(cancel, bool) else evaluate(cancel, github=github), name)
            groups[name] = render(conc["group"], {"github": github})
            self.assertEqual(groups[name], render(conc["group"], {"github": {**github, "sha": "s2", "run_id": "r2"}}))
        self.assertEqual(len(set(groups.values())), len(self.inner), groups)


class UatPrWorkflow(unittest.TestCase):
    def setUp(self):
        self.gate = load(WORKFLOWS / "uat-pr.yml")["jobs"]["gate"]

    def test_uses_sha_and_uat_ref_agree(self):
        sha = self.gate["uses"].rsplit("@", 1)[1]
        self.assertRegex(sha, r"^[0-9a-f]{40}$")
        self.assertEqual(sha, self.gate["with"]["uat_ref"])

    def test_gate_is_read_only_with_no_secrets(self):
        self.assertEqual(self.gate["permissions"], {"contents": "read"})
        self.assertNotIn("secrets", self.gate)

    def test_never_uses_pull_request_target(self):
        self.assertNotIn("pull_request_target", triggers(load(WORKFLOWS / "label-checks.yml")))


if __name__ == "__main__":
    unittest.main()
