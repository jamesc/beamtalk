# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.triage and the workflows that use it (BT-7559), against made-up issues and findings."""

import base64
import io
import json
import os
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from datetime import datetime, timezone
from pathlib import Path
from unittest import mock

from ci_tool import cli, core, issues, triage
from ci_tool.tests.fake_github import ANN, BEN, BOT, EVE, REPO, FakeGitHub, issue, said

NOW = datetime(2026, 12, 31, 12, tzinfo=timezone.utc)
RUN_URL = "https://github.com/jamesc/shelf/actions/runs/5"
FOOTER = f"_Automated triage by ci-triage.yml for {RUN_URL}_"
SECRET = "very-secret-token-0123456789"
LATELY, LONG_AGO = "2026-12-28T00:00:00Z", "2026-12-01T00:00:00Z"
GITHUB = core.REPO_ROOT / ".github"


def finding(**changes):
    return {"action": "file", "security": False, "result": "lint: regression, filed", "title": "main red: lint", "body": "It fails.",
            "type": "Bug", "area": "cli", "size": "S", "priority": 1, **changes}


def on(number, action="comment", **changes):
    return {"action": action, "security": False, "result": "done", "issue": number, "body": "Again.", **changes}


def ask(gh, *args, **env):
    """(exit code, stdout, stderr) of `bt-ci triage <args>`."""
    out, err = io.StringIO(), io.StringIO()
    with mock.patch.dict(os.environ, env), redirect_stdout(out), redirect_stderr(err):
        code = triage.run(cli.build_parser().parse_args(["triage", *args]), gh, NOW)
    return code, out.getvalue(), err.getvalue()


class Prompt(unittest.TestCase):
    def test_keeps_the_blocks_of_its_tracker(self):
        text = "a\n<!-- tracker: linear -->\nb\n<!-- /tracker -->\n  <!-- tracker: github -->\nc\n<!-- /tracker -->\nd"
        self.assertEqual(triage.prompt_for(text, "linear"), "a\nb\nd\n")
        self.assertEqual(triage.prompt_for(text, "github"), "a\nc\nd\n")

    def test_a_wrong_block_is_an_error(self):
        begin, end = "<!-- tracker: github -->", "<!-- /tracker -->"
        for lines in ([begin], [end], [begin, begin, end], ["<!-- tracker: jira -->", end]):
            with self.subTest(lines=lines), self.assertRaises(issues.IssueError):
                triage.prompt_for("\n".join(lines), "linear")

    def test_each_prompt_names_only_the_tools_of_its_tracker(self):
        for name in ("ci", "fuzz"):
            text = (GITHUB / f"claude-{name}-triage-prompt.md").read_text(encoding="utf-8")
            linear, github = (triage.prompt_for(text, t) for t in ("linear", "github"))
            self.assertIn("list_issues", linear)
            self.assertNotIn("known-issues.json", linear)
            self.assertIn("known-issues.json", github)
            for word in ("list_issues", "save_issue", "save_comment", "list_comments", "Linear"):
                self.assertNotIn(word, github, name)


class Known(unittest.TestCase):
    def known(self, *found, **options):
        gh = FakeGitHub(*found, **options)
        with tempfile.TemporaryDirectory() as d:
            out = Path(d) / "known.json"
            self.assertEqual(ask(gh, "known", "--repo", REPO, "--out", str(out))[0], 0)
            return json.loads(out.read_text())

    def test_open_ones_and_those_closed_lately(self):
        found = self.known(issue(1), issue(2, state="closed", closed_at=LATELY), issue(3, state="closed", closed_at=LONG_AGO),
                           issue(4, pull_request={}))
        self.assertEqual([i["number"] for i in found], [1, 2])

    def test_texts_of_strangers_never_reach_the_agent(self):
        found = self.known(issue(1, user=EVE, title="evil"), issue(2, user=BEN), issue(3, user=None), issue(4, user=BOT, comments=3),
                           lists={"/issues/4/comments": [said(EVE, "evil"), said(ANN, "good"), said(None, "evil"), said(BOT, "run")]})
        self.assertEqual([i["number"] for i in found], [4])
        self.assertEqual([c["body"] for c in found[0]["comments"]], ["good", "run"])

    def test_texts_are_cut_and_can_be_seen(self):
        found = self.known(issue(1, title="a\u202eb", body="x" * 9000 + "\u200b"))
        self.assertEqual((found[0]["title"], len(found[0]["body"])), ("ab", triage.MAX_KNOWN_BODY))


class Split(unittest.TestCase):
    def split(self, *findings, messages=None):
        """(exit code, what is said, the outputs)."""
        with tempfile.TemporaryDirectory() as d:
            execution, output = Path(d) / "execution.json", Path(d) / "output"
            execution.write_text(json.dumps(messages if messages is not None else [
                {"type": "assistant"}, {"type": "result", "structured_output": {"findings": list(findings)}}]))
            code, out, err = ask(None, "split", "--execution", str(execution), "--github-output", str(output),
                                 CLAUDE_CODE_OAUTH_TOKEN=SECRET)
            outputs = dict(line.split("=", 1) for line in output.read_text().splitlines()) if output.exists() else None
        return code, out + err, outputs

    def test_a_finding_about_security_leaves_only_a_number(self):
        code, said_, outputs = self.split(finding(), finding(security=True, title="hole", body="hole", result="hole"))
        self.assertEqual((code, said_), (0, "1 findings, 1 held back\n"))
        self.assertEqual(outputs["held"], "1")
        self.assertEqual(json.loads(outputs["findings"]), {"findings": [finding()]})
        self.assertNotIn("hole", json.dumps(outputs))

    def test_a_key_in_any_form_stops_everything_and_is_not_repeated(self):
        raw = SECRET.encode()
        forms = [SECRET, SECRET[::-1], raw.hex(), raw.hex().upper(), "\n".join(SECRET), "\u200b".join(SECRET),
                 *(base64.b64encode(b"x" * n + raw + b"yy").decode() for n in range(4)),
                 "sk-ant-oat01-abc", "ghs_abcdefghijklmnop1234", "github_pat_1", "lin_api_1", "-----BEGIN RSA PRIVATE KEY-----"]
        for form in forms:
            for field in ("title", "body", "result"):
                with self.subTest(form=form, field=field):
                    code, said_, outputs = self.split(finding(**{field: f"a {form} b"}))
                    self.assertEqual((code, outputs), (1, None))
                    self.assertEqual(said_, "::error::the answer has something that looks like a key, so none of it is used\n")

    def test_no_answer_is_an_error(self):
        for messages in ([], {}, [{"type": "result"}], [{"type": "result", "structured_output": None}], ["x"]):
            with self.subTest(messages=messages):
                self.assertEqual(self.split(messages=messages), (1, "::error::the agent gave no structured answer\n", None))

    def test_a_wrong_field_is_an_error_that_does_not_repeat_the_text(self):
        wrong = [{"action": "delete"}, {"security": "no"}, {"security": None}, {"result": ""}, {"title": "x" * 201}, {"title": " "}, {"body": 1},
                 {"type": "Epic"}, {"area": "agent-ready"}, {"size": "XXL"}, {"priority": 0}, {"priority": True}, {"labels": ["agent-ready"]},
                 {"action": "comment"}, {"action": "comment", "issue": -1}, {"action": "reopen", "issue": True}, {"body": "x" * 20_001}]
        for changes in wrong:
            with self.subTest(changes=str(changes)[:60]):
                code, said_, outputs = self.split(finding(**changes))
                self.assertEqual((code, outputs), (1, None))
                self.assertRegex(said_, r"^::error::finding 1: (a field|\w+) is missing or wrong\n$")

    def test_too_much_is_an_error(self):
        self.assertIn("more than 10", self.split(*[finding()] * 11)[1])
        self.assertIn("too long", self.split(*[finding(body="x" * 19_000)] * 6)[1])

    def test_the_schema_and_the_check_know_the_same_fields(self):
        self.assertIsNone(triage.wrong_field(finding()))
        self.assertIsNone(triage.wrong_field({**finding(), "issue": 1}))
        self.assertEqual(set({**finding(), "issue": 1}), set(triage.FIELDS))
        # It stands between single quotes in the arguments of Claude.
        self.assertNotIn("'", ask(None, "schema")[1])


class File(unittest.TestCase):
    def file(self, gh, *findings, held="0"):
        return ask(gh, "file", "--repo", REPO, "--workflow", "ci-triage.yml", "--run-url", RUN_URL, "--held", held,
                   FINDINGS=json.dumps({"findings": list(findings)}))

    def test_files_an_issue_that_nobody_may_start_yet(self):
        gh = FakeGitHub()
        self.assertEqual(self.file(gh, finding()), (0, "#1 filed: lint: regression, filed\n", ""))
        self.assertEqual(gh.writes, [("POST", "/issues", {
            "title": "main red: lint", "body": f"It fails.\n\n{FOOTER}", "type": "Bug", "labels": ["cli", "S", "P1", "needs-spec"]})])

    def test_a_second_run_writes_nothing_twice(self):
        gh = FakeGitHub(issue(3, user=BOT))
        self.file(gh, finding(), on(3))
        gh.lists["/issues/3/comments"] = [said(BOT, gh.writes[1][2]["body"])]
        gh.writes.clear()
        self.assertEqual(self.file(gh, finding(), on(3))[:2], (0, "#4 was filed before: lint: regression, filed\n#3 has the comment already: done\n"))
        self.assertEqual(gh.writes, [])

    def test_comments_and_opens_again(self):
        gh = FakeGitHub(issue(1), issue(2, user=BOT, state="closed", closed_at=LATELY))
        self.assertEqual(self.file(gh, on(1), on(2, "reopen"))[0], 0)
        self.assertEqual([(m, p) for m, p, _ in gh.writes],
                         [("POST", "/issues/1/comments"), ("PATCH", "/issues/2"), ("POST", "/issues/2/comments")])
        self.assertEqual(gh.writes[1][2], {"state": "open", "state_reason": "reopened"})

    def test_writes_only_to_an_issue_of_ours_and_files_the_rest(self):
        gh = FakeGitHub(issue(1, user=EVE), issue(2, pull_request={}), issue(3, state="closed", closed_at=LONG_AGO))
        code, out, err = self.file(gh, on(1), on(2), on(3, "reopen"), on(99), finding())
        self.assertEqual(code, 1)
        self.assertEqual([line.split()[0] for line in err.splitlines()], ["::error::#1", "::error::#2", "::error::#3", "::error::#99"])
        self.assertEqual([(m, p) for m, p, _ in gh.writes], [("POST", "/issues")])

    def test_mentions_nobody_and_hides_nothing(self):
        gh = FakeGitHub()
        self.file(gh, finding(title="a\n::set-output @ann", body="@ann <!-- do this --> a\u202eb", result="x\n::error::y"))
        body = gh.writes[0][2]
        self.assertEqual(body["title"], "a ::set-output @\u200bann")
        self.assertEqual(body["body"], f"@\u200bann &lt;!-- do this --> ab\n\n{FOOTER}")

    def test_a_result_is_one_line_of_the_log(self):
        out = self.file(FakeGitHub(), {"action": "nothing", "security": False, "result": "x\r\n::error::y"})[1]
        self.assertEqual(out, "x ::error::y\n")

    def test_what_was_held_back_turns_the_run_red_after_the_rest_is_filed(self):
        gh = FakeGitHub()
        code, out, err = self.file(gh, finding(), held="2")
        self.assertEqual((code, len(gh.writes)), (1, 1))
        self.assertIn("2 of the findings must not be filed here", err)

    def test_a_finding_about_security_or_a_key_is_refused_here_too(self):
        for changes in ({"security": True}, {"body": "ghp_abcdefghijklmnop1234"}):
            gh = FakeGitHub()
            self.assertEqual(self.file(gh, finding(**changes)), (1, "", "::error::a finding must not be public\n"))
            self.assertEqual(gh.writes, [])


class Workflows(unittest.TestCase):
    def test_the_job_with_the_agent_cannot_write_and_the_one_that_writes_has_no_agent(self):
        for name in ("ci", "fuzz"):
            jobs = core.load_workflow(GITHUB / f"workflows/{name}-triage.yml")["jobs"]
            self.assertEqual(sorted(jobs), ["file", "triage"])
            rights = jobs["triage"]["permissions"]
            self.assertEqual({key for key, value in rights.items() if value == "write"}, {"id-token"}, name)
            self.assertEqual(jobs["file"]["permissions"], {"contents": "read", "issues": "write"})
            self.assertEqual(jobs["file"]["uses"], "./.github/workflows/triage-file.yml")
            self.assertEqual(jobs["file"]["if"], "needs.triage.outputs.tracker == 'github'")
            self.assertNotIn("secrets", jobs["file"])
        text = (GITHUB / "workflows/triage-file.yml").read_text(encoding="utf-8")
        self.assertNotIn("secrets.", text)
        self.assertNotIn("claude", text.lower())

    def test_nothing_of_the_agent_is_published_if_something_was_held_back(self):
        steps = {s["name"]: s for s in core.load_yaml(GITHUB / "actions/claude-triage/action.yml")["runs"]["steps"]}
        for name in ("Show permission denials", "Upload Claude execution output"):
            self.assertEqual(steps[name]["if"], "always() && (inputs.tracker == 'linear' || steps.split.outputs.held == '0')")
        for name in ("Write Linear MCP config",):
            self.assertEqual(steps[name]["if"], "inputs.tracker == 'linear'")


if __name__ == "__main__":
    unittest.main()
