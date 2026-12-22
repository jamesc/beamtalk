# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The incremental diff of claude-review.yml holds the author's changes only (BT-6861).

Each case builds a small repository with a remote, so the reviewed head, the merge base and
the fetch of a force-pushed commit are the real ones. The workflow tests at the end pin what
the script relies on: the marker, and no PR text in a `run:` script.
"""

import json
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

import claude_review_ranges as crr

ROOT = Path(__file__).resolve().parents[2]
REVIEW_YML = ROOT / ".github/workflows/claude-review.yml"
PROMPT = ROOT / ".github/claude-review-prompt.md"
BOT = "github-actions[bot]"
ENV = {**{k: v for k, v in os.environ.items() if not k.startswith("GIT_")},
       "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_NOSYSTEM": "1",
       "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@example.com",
       "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@example.com"}
LINES = [f"line {n}" for n in range(1, 61)]


def marked(sha, user=BOT, text="✅ **Claude Review**"):
    return {"user": user, "body": f"{text}\n\n<!-- claude-review-head: {sha} -->"}


def changed_lines(diff):
    """The added and removed lines of a diff, without the file headers."""
    return [l for l in diff.splitlines()
            if l[:1] in "+-" and not l.startswith(("+++ ", "--- "))]


class Repo(unittest.TestCase):
    """`work` pushes to `origin`; `ci` is the runner's fresh clone, made by `review`."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)
        self.work = self.tmp / "work"
        self.origin = self.tmp / "origin.git"
        self.runs = 0
        self.sh(self.tmp, "init", "-q", "--bare", "-b", "main", str(self.origin))
        # As GitHub does, serve a commit that is on no branch any more.
        self.sh(self.origin, "config", "uploadpack.allowAnySHA1InWant", "true")
        self.sh(self.tmp, "init", "-q", "-b", "main", str(self.work))
        self.git("remote", "add", "origin", str(self.origin))
        self.base = self.commit("start", {"a.txt": LINES, "main.txt": ["m0"]})
        self.git("push", "-q", "origin", "main")
        self.git("checkout", "-q", "-b", "pr")
        self.first = self.commit("pr: line 5", {"a.txt": self.edit({5: "PR five"})})

    def sh(self, cwd, *args, ok=(0,)):
        done = subprocess.run(["git", *args], cwd=cwd, env=ENV, capture_output=True, text=True)
        self.assertIn(done.returncode, ok, done.stderr + done.stdout)
        return done.stdout.strip()

    def git(self, *args, **kw):
        return self.sh(self.work, *args, **kw)

    def edit(self, changes):
        lines = (self.work / "a.txt").read_text().splitlines()
        for number, text in changes.items():
            lines[number - 1] = text
        return lines

    def commit(self, message, files):
        for name, lines in files.items():
            path = self.work / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text("\n".join(lines) + "\n")
        self.git("add", "-A")
        self.git("commit", "-q", "-m", message)
        return self.git("rev-parse", "HEAD")

    def on_main(self, files):
        """Commit to main and push it, then go back to the PR branch."""
        self.git("checkout", "-q", "main")
        sha = self.commit("main moves", files)
        self.git("push", "-q", "origin", "main")
        self.git("checkout", "-q", "pr")
        return sha

    def review(self, *reviews, base_sha=None, base_ref="main"):
        """Push the PR branch and run the script in a fresh clone, as the workflow does."""
        self.git("push", "-q", "--force", "origin", "pr")
        self.runs += 1
        ci = self.tmp / f"ci{self.runs}"
        self.sh(self.tmp, "clone", "-q", "--no-local", "-b", "pr", str(self.origin), str(ci))
        listed, note, out = (self.tmp / f"{n}{self.runs}" for n in ("reviews", "note", "out"))
        listed.write_text("".join(json.dumps(r, ensure_ascii=False) + "\n" for r in reviews),
                          encoding="utf-8")
        done = subprocess.run(
            ["python3", str(ROOT / "scripts/ci/claude_review_ranges.py"),
             "--base-ref", base_ref, "--base-sha", base_sha or self.base,
             "--head", self.git("rev-parse", "HEAD"), "--reviews", str(listed),
             "--out", str(ci), "--note", str(note), "--github-output", str(out)],
            cwd=ci, env=ENV, capture_output=True, text=True)
        self.assertEqual(done.returncode, 0, done.stderr)
        self.ranges = dict(l.split("=", 1) for l in out.read_text().splitlines())
        # The ranges are pasted into the prompt as `git diff` arguments.
        for name in ("full", "incr"):
            self.sh(ci, "diff", *self.ranges[name].split())
        return ((ci / ".claude-review-full.diff").read_text(),
                (ci / ".claude-review-incr.diff").read_text(), note.read_text())

    # --- The kinds of push ---

    def test_a_first_review_gets_the_full_pr_as_its_increment(self):
        full, incr, note = self.review()
        self.assertEqual(changed_lines(full), ["-line 5", "+PR five"])
        self.assertEqual(incr, full)
        self.assertIn("No earlier completed review", note)

    def test_an_ordinary_push(self):
        self.commit("pr: line 40", {"a.txt": self.edit({40: "PR forty"})})
        full, incr, note = self.review(marked(self.first))
        self.assertEqual(changed_lines(full),
                         ["-line 5", "+PR five", "-line 40", "+PR forty"])
        self.assertEqual(changed_lines(incr), ["-line 40", "+PR forty"])
        self.assertNotIn("base branch also moved", note)

    def test_a_merge_without_conflicts_changes_nothing(self):
        moved = self.on_main({"main.txt": ["from main"], "a.txt": self.main_edit({50: "main 50"})})
        self.git("merge", "-q", "--no-edit", "main")
        full, incr, note = self.review(marked(self.first))
        self.assertEqual(changed_lines(full), ["-line 5", "+PR five"])
        self.assertEqual(incr, "")
        self.assertIn("NOTHING changed in this PR's own diff", note)
        self.assertIn(f"{self.base}..{moved}", note)
        self.assertNotIn("conflict", note)

    def main_edit(self, changes):
        return [changes.get(n, line) for n, line in enumerate(LINES, 1)]

    def test_a_merge_and_a_commit_show_only_the_commit(self):
        self.on_main({"main.txt": ["from main"]})
        self.git("merge", "-q", "--no-edit", "main")
        self.commit("pr: line 40", {"a.txt": self.edit({40: "PR forty"})})
        _, incr, note = self.review(marked(self.first))
        self.assertEqual(changed_lines(incr), ["-line 40", "+PR forty"])
        self.assertIn("base branch also moved", note)

    def test_a_merge_with_a_conflict_resolution_shows_the_resolution(self):
        self.on_main({"main.txt": ["from main"], "a.txt": self.main_edit({5: "main five"})})
        self.git("merge", "-q", "--no-edit", "main", ok=(1,))
        self.commit("merge", {"a.txt": [LINES[0], *LINES[1:4], "both five", *LINES[5:]]})
        full, incr, note = self.review(marked(self.first))
        self.assertEqual(changed_lines(full), ["-main five", "+both five"])
        lines = changed_lines(incr)
        self.assertEqual([l for l in lines if l[0] == "+"], ["+both five"])
        for shown in ("-main five", "-PR five", "-======="):
            self.assertIn(shown, lines)
        self.assertNotIn("from main", incr)
        self.assertIn("Check each resolution", note)

    def test_a_force_push_that_rebases_shows_only_the_new_change(self):
        self.git("push", "-q", "origin", "pr")
        self.on_main({"main.txt": ["from main"]})
        self.git("rebase", "-q", "main")
        self.commit("pr: line 40", {"a.txt": self.edit({40: "PR forty"})})
        self.git("reset", "-q", "--soft", "main")
        self.git("commit", "-q", "-m", "squashed")
        # The clone doesn't have the old head: it is on no branch, and is fetched by SHA.
        full, incr, _ = self.review(marked(self.first))
        self.assertEqual(changed_lines(full),
                         ["-line 5", "+PR five", "-line 40", "+PR forty"])
        self.assertEqual(changed_lines(incr), ["-line 40", "+PR forty"])

    def test_a_force_push_that_drops_a_change_shows_it_going_away(self):
        reviewed = self.commit("pr: line 40", {"a.txt": self.edit({40: "PR forty"})})
        self.git("push", "-q", "origin", "pr")
        self.git("reset", "-q", "--hard", self.first)
        _, incr, _ = self.review(marked(reviewed))
        self.assertEqual(changed_lines(incr), ["-PR forty", "+line 40"])

    def test_a_rebase_onto_an_older_main_does_not_show_mains_changes(self):
        self.on_main({"main.txt": ["from main"]})
        self.git("merge", "-q", "--no-edit", "main")
        reviewed = self.git("rev-parse", "HEAD")
        self.git("push", "-q", "origin", "pr")
        self.git("reset", "-q", "--hard", self.first)
        _, incr, _ = self.review(marked(reviewed))
        self.assertEqual(incr, "")

    def test_a_reviewed_commit_that_is_gone_falls_back_to_the_full_pr(self):
        full, incr, note = self.review(marked("1" * 40))
        self.assertEqual(incr, full)
        self.assertNotEqual(full, "")
        self.assertIn("gone after a force-push", note)

    # --- Conflicts without markers: the resolution shows no difference ---

    def assert_full_for_hidden_conflict(self, reviewed):
        full, incr, note = self.review(marked(reviewed))
        self.assertNotEqual(full, "")
        self.assertEqual(incr, full)
        self.assertNotIn("NOTHING", note)
        self.assertIn("conflicts with its new base", note)

    def test_keeping_a_file_that_main_deleted(self):
        self.git("checkout", "-q", "main")
        self.git("rm", "-q", "a.txt")
        self.git("commit", "-q", "-m", "main deletes a.txt")
        self.git("push", "-q", "origin", "main")
        self.git("checkout", "-q", "pr")
        self.git("merge", "-q", "--no-edit", "main", ok=(1,))
        self.git("add", "a.txt")
        self.git("commit", "-q", "-m", "merge, keep a.txt")
        self.assert_full_for_hidden_conflict(self.first)

    def test_taking_mains_side_of_a_binary(self):
        reviewed = self.commit("pr: binary", {"b.bin": ["\0pr"]})
        self.on_main({"b.bin": ["\0main"]})
        self.git("merge", "-q", "--no-edit", "main", ok=(1,))
        self.git("checkout", "--theirs", "b.bin")
        self.git("add", "b.bin")
        self.git("commit", "-q", "-m", "merge, take main's b.bin")
        self.assert_full_for_hidden_conflict(reviewed)

    def test_a_file_added_to_a_directory_that_main_renamed(self):
        self.git("checkout", "-q", "main")
        self.commit("dir", {"old/x.txt": LINES, "old/y.txt": LINES[:30]})
        self.git("push", "-q", "origin", "main")
        self.git("checkout", "-q", "pr")
        self.git("merge", "-q", "--no-edit", "main")
        reviewed = self.commit("pr: old/new.txt", {"old/new.txt": ["added by the PR"]})
        self.git("checkout", "-q", "main")
        self.git("mv", "old", "new")
        self.git("commit", "-q", "-m", "main renames old")
        self.git("push", "-q", "origin", "main")
        self.git("checkout", "-q", "pr")
        self.git("merge", "-q", "--no-edit", "main", ok=(1,))
        self.git("add", "-A")
        self.git("commit", "-q", "-m", "merge, follow the rename")
        self.assert_full_for_hidden_conflict(reviewed)

    # --- The review list ---

    def test_a_review_with_an_exotic_line_separator_is_read(self):
        other = {"user": "someone", "body": "a\u0085b\u2028c"}
        self.commit("pr: line 40", {"a.txt": self.edit({40: "PR forty"})})
        _, incr, _ = self.review(marked(self.first), other)
        self.assertEqual(changed_lines(incr), ["-line 40", "+PR forty"])

    # --- The base ---

    def test_a_base_sha_older_than_the_merged_main_does_not_leak_main_into_the_pr(self):
        self.on_main({"main.txt": ["from main"]})
        self.git("merge", "-q", "--no-edit", "main")
        full, _, _ = self.review(base_sha=self.base)
        self.assertNotIn("from main", full)

    def test_a_deleted_base_branch_falls_back_to_the_events_base_sha(self):
        full, _, _ = self.review(base_ref="gone")
        self.assertEqual(changed_lines(full), ["-line 5", "+PR five"])

    # --- The filter ---

    def test_a_push_of_excluded_files_only_is_not_called_unchanged(self):
        self.commit("lock", {"sub/x.lock": ["1"], "sub/fixtures/f.txt": ["f"]})
        full, incr, note = self.review(marked(self.first))
        self.assertEqual(incr, "")
        self.assertNotIn(".lock", full)
        self.assertIn("only in the excluded files", note)
        self.assertNotIn("NOTHING", note)


class LastReviewed(unittest.TestCase):
    A, B, HEAD = "a" * 40, "b" * 40, "c" * 40

    def last(self, *reviews):
        return crr.last_reviewed([json.dumps(r) for r in reviews], self.HEAD)

    def test_the_newest_review_wins(self):
        self.assertEqual(self.last(marked(self.A), marked(self.B)), self.B)

    def test_a_rerun_does_not_count_the_review_of_its_own_head(self):
        self.assertEqual(self.last(marked(self.A), marked(self.HEAD)), self.A)
        self.assertIsNone(self.last(marked(self.HEAD)))

    def test_only_the_bots_own_last_line_counts(self):
        self.assertIsNone(self.last(marked(self.A, user="someone")))
        quoted = marked(self.B, text=marked(self.A)["body"])
        self.assertEqual(self.last(quoted), self.B)
        self.assertIsNone(self.last({"user": BOT, "body": quoted["body"] + "\nmore"}))

    def test_a_review_without_a_marker_or_a_body_is_skipped(self):
        self.assertIsNone(self.last({"user": BOT, "body": None}, {"user": BOT, "body": "x"}))


class Workflow(unittest.TestCase):
    def setUp(self):
        self.text = REVIEW_YML.read_text()
        self.steps = {s.get("name"): s
                      for s in yaml.safe_load(self.text)["jobs"]["review"]["steps"]}

    def test_the_posted_marker_is_the_one_the_script_reads(self):
        script = self.steps["Post PR review"]["with"]["script"]
        self.assertIn("body: b + headMarker,", script)
        self.assertIn("reviewedHead = verdict === null ? 'incomplete' : "
                      "context.payload.pull_request.head.sha;", script)
        template = re.search(r"headMarker = `(\\n\\n<!-- claude-review-head: .*?)`;", script)[1]

        def last(text, head):
            body = text + template.replace("\\n", "\n").replace("${reviewedHead}", head)
            return crr.last_reviewed([json.dumps({"user": BOT, "body": body})], "c" * 40)

        self.assertEqual(last("text", "a" * 40), "a" * 40)
        # Without a verdict, a finding that ends in a marker must not count as a review.
        self.assertIsNone(last(marked("b" * 40)["body"], "incomplete"))

    def test_the_diff_step_runs_mains_script_and_no_code_of_the_pr(self):
        script = "scripts/ci/claude_review_ranges.py"
        with tempfile.TemporaryDirectory() as tmp:
            repo, temp = Path(tmp) / "repo", Path(tmp) / "temp"
            temp.mkdir()
            (temp / "claude-reviews.jsonl").write_text("")

            def run(*args):
                return subprocess.run(args, cwd=repo, env=ENV, check=True,
                                      capture_output=True, text=True).stdout.strip()

            def step(head):
                return subprocess.run(
                    ["bash", "-e", "-c", self.steps["Compute diff ranges"]["run"]],
                    cwd=repo, capture_output=True, text=True,
                    env={**ENV, "RUNNER_TEMP": str(temp), "GITHUB_WORKSPACE": str(repo),
                         "GITHUB_OUTPUT": str(temp / "out"), "BASE_REF": "main",
                         "BASE_SHA": base, "HEAD_SHA": head})

            (repo / "scripts/ci").mkdir(parents=True)
            run("git", "init", "-q", "-b", "main")
            (repo / "x").write_text("x\n")
            run("git", "add", "-A")
            run("git", "commit", "-q", "-m", "no script yet")
            base = run("git", "rev-parse", "HEAD")
            run("git", "update-ref", "refs/remotes/origin/main", base)
            evil = "raise SystemExit('PR code ran')\n"
            for name in (script, "scripts/ci/json.py", "json.py"):
                (repo / name).write_text(evil)
            missing = step(base)
            self.assertNotEqual(missing.returncode, 0, "must fail when main has no script")
            self.assertNotIn("PR code ran", missing.stderr)

            (repo / script).write_text((ROOT / script).read_text())
            run("git", "add", script)
            run("git", "commit", "-q", "-m", "script on main")
            base = run("git", "rev-parse", "HEAD")
            run("git", "update-ref", "refs/remotes/origin/main", base)
            (repo / script).write_text(evil)
            run("git", "add", "-A")
            run("git", "commit", "-q", "-m", "pr")
            done = step(run("git", "rev-parse", "HEAD"))
            self.assertEqual(done.returncode, 0, done.stderr)
            self.assertIn("No earlier completed review", done.stdout)

    def test_the_description_reaches_the_reviewer_as_data(self):
        name = ".claude-review-description.md"
        self.assertIn(name, PROMPT.read_text())
        hostile = "$(touch pwned) `touch pwned` \"; touch pwned #\n%s\\n"
        long = hostile + "\u3042" * 65_536  # over the 128 KiB Linux allows one variable
        event = json.dumps({"pull_request": {"title": hostile, "body": long}})
        for gh, want in (("printf '# T\\n\\nB\\n'", "# T\n\nB\n"),
                         ("echo partial; exit 1", f"# {hostile}\n\n{long}\n")):
            with self.subTest(gh=gh), tempfile.TemporaryDirectory() as tmp:
                (Path(tmp) / "gh").write_text(f"#!/bin/sh\n{gh}\n")
                (Path(tmp) / "gh").chmod(0o755)
                (Path(tmp) / "event.json").write_text(event, encoding="utf-8")
                subprocess.run(
                    ["bash", "-e", "-c", self.steps["Fetch PR description"]["run"]],
                    cwd=tmp, check=True, capture_output=True,
                    env={**ENV, "PATH": f"{tmp}:{ENV['PATH']}", "GITHUB_WORKSPACE": tmp,
                         "GITHUB_REPOSITORY": "o/r", "PR_NUMBER": "1",
                         "GITHUB_EVENT_PATH": f"{tmp}/event.json"})
                self.assertEqual((Path(tmp) / name).read_text(encoding="utf-8"), want)
                self.assertFalse((Path(tmp) / "pwned").exists())

    def test_the_retry_runs_with_the_same_arguments(self):
        first, retry = (self.steps[n]["with"] for n in (
            "Run Claude review", "Retry Claude review (no verdict from first attempt)"))
        self.assertEqual(first, retry)
        self.assertIn("--effort medium", first["claude_args"])

    def test_no_retry_without_a_prompt(self):
        for name in ("Wait before retry",
                     "Retry Claude review (no verdict from first attempt)"):
            self.assertIn("steps.load_prompt.outcome == 'success'", self.steps[name]["if"])

    def test_no_run_script_interpolates_an_expression(self):
        for name, step in self.steps.items():
            self.assertNotIn("${{", step.get("run", ""), name)

    def test_the_prompt_step_fills_every_placeholder(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "output"
            (Path(tmp) / "claude-review-note.txt").write_text("NOTE & | text\n")
            subprocess.run(
                ["bash", "-e", "-c", self.steps["Load review prompt"]["run"]], cwd=ROOT,
                check=True, env={**ENV, "RUNNER_TEMP": tmp, "GITHUB_OUTPUT": str(out),
                                 "INCR_RANGE": "INCR", "FULL_RANGE": "FULL"})
            prompt = out.read_text()
        self.assertIn("since the last review:\nNOTE & | text\n- Review the FULL", prompt)
        self.assertIn("git diff INCR", prompt)
        self.assertNotRegex(prompt, r"__(INCR|FULL)_RANGE__|__PUSH_NOTE__")
        self.assertEqual(PROMPT.read_text().count("__PUSH_NOTE__"), 1)


if __name__ == "__main__":
    unittest.main()
