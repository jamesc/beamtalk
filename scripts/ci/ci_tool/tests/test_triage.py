# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for ci_tool.triage and the workflows that use it (BT-7559), against made-up issues and findings."""

import base64
import io
import json
import os
import re
import subprocess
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
SINCE = "2026-12-30T11:00:00Z"  # after the comments of the made-up issues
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
            for word in ("list_issues", "save_issue", "save_comment", "list_comments", "Linear", "gh run", "gh pr", "gh api", "git show", "git log"):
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

    def test_the_comments_of_other_issues_are_only_counted(self):
        self.assertEqual(self.known(issue(1, user=ANN, comments=2))[0]["comments_not_shown"], 2)

    def test_reads_the_comments_of_one_issue_without_those_of_strangers(self):
        gh = FakeGitHub(issue(1, user=ANN), lists={"/issues/1/comments": [said(EVE, "evil"), said(None, "evil"), said(BOT, "run 5\nmore"), said(ANN, "ok")]})
        code, out, _ = ask(gh, "read", "comments", "1", GITHUB_REPOSITORY=REPO)
        self.assertEqual(code, 0)
        self.assertNotIn("evil", out)
        for text in ("| run 5\n| more\n", "| ok\n"):
            self.assertIn(text, out)
        self.assertEqual(gh.writes, [])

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
                 "sk-ant-oat01-abc", "ghs_abcdefghijklmnop1234", "github_pat_11ABCDEFGH0", "lin_api_abcdefghij1", "-----BEGIN RSA PRIVATE KEY-----"]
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
        self.assertIn("has no finding", self.split()[1])
        self.assertIn("more than 10", self.split(*[finding()] * 11)[1])
        self.assertIn("too long", self.split(*[finding(body="x" * 19_000)] * 6)[1])

    def test_the_schema_and_the_check_know_the_same_fields(self):
        self.assertIsNone(triage.wrong_field(finding()))
        self.assertIsNone(triage.wrong_field({**finding(), "issue": 1}))
        self.assertEqual(set({**finding(), "issue": 1}), set(triage.FIELDS))
        # It stands between single quotes in the arguments of Claude.
        self.assertNotIn("'", ask(None, "schema")[1])


class File(unittest.TestCase):
    def file(self, gh, *findings, held="0", run_url=RUN_URL):
        return ask(gh, "file", "--repo", REPO, "--workflow", "ci-triage.yml", "--run-url", run_url, "--held", held,
                   FINDINGS=json.dumps({"findings": list(findings)}))

    def test_files_an_issue_that_nobody_may_start_yet(self):
        gh = FakeGitHub()
        self.assertEqual(self.file(gh, finding()), (0, "- #1 filed: lint: regression, filed\n", ""))
        self.assertEqual(gh.writes, [("POST", "/issues", {
            "title": "main red: lint", "body": f"It fails.\n\n{FOOTER}", "type": "Bug", "labels": ["cli", "S", "P1", "needs-spec"]})])

    def test_a_second_run_writes_nothing_twice(self):
        gh = FakeGitHub(issue(3, user=BOT))
        self.file(gh, finding(), on(3))
        gh.writes.clear()
        self.assertEqual(self.file(gh, finding(), on(3))[:2], (0, "- #4 was filed before: lint: regression, filed\n- #3 has the comment already: done\n"))
        self.assertEqual(gh.writes, [])

    def test_a_second_run_leaves_closed_what_a_person_closed_meanwhile(self):
        gh = FakeGitHub(issue(3, user=BOT, state="closed", closed_at=LATELY))
        self.file(gh, finding(), on(3, "reopen"))
        self.assertEqual(gh.issues[3]["state"], "open")
        for number in (3, 4):
            gh.issues[number] |= {"state": "closed", "closed_at": SINCE, "state_reason": "completed"}
        gh.writes.clear()
        self.assertEqual(self.file(gh, finding(), on(3, "reopen"))[:2],
                         (0, "- #4 was filed before: lint: regression, filed\n- #3 has the comment already: done\n"))
        self.assertEqual(gh.writes, [])
        # Another run with the title of a closed issue is a new one.
        self.assertIn("#5 filed", self.file(gh, finding(body="Something else"), run_url=RUN_URL + "6")[1])

    def test_a_run_opens_an_issue_again_only_once_whatever_the_agent_says(self):
        gh = FakeGitHub(issue(3, user=BOT, state="closed", closed_at=LATELY))
        self.file(gh, on(3, "reopen"))
        gh.issues[3] |= {"state": "closed", "closed_at": SINCE, "state_reason": "completed"}
        self.assertIn("it stays closed", self.file(gh, on(3, "reopen", body="In other words"))[1])
        self.assertEqual(gh.issues[3]["state"], "closed")

    def test_says_that_something_was_held_back_also_if_nothing_else_is_left(self):
        gh = FakeGitHub()
        code, out, err = self.file(gh, held="1")
        self.assertEqual((code, out, gh.writes), (1, "", []))
        self.assertIn("1 of the findings must not be filed here. The owner looks at", err)
        self.assertIn("no finding", self.file(gh)[2])
        # Nor does it get lost if GitHub doesn't answer.
        code, _, err = self.file(FakeGitHub(broken="/issues"), finding(), held="1")
        self.assertEqual(code, 1)
        self.assertIn("1 of the findings must not be filed here", err)

    def test_what_a_run_filed_stays_closed_whatever_the_agent_says_next(self):
        gh = FakeGitHub()
        self.file(gh, finding())
        for reason in ("completed", "not_planned"):
            gh.issues[1] |= {"state": "closed", "closed_at": SINCE, "state_reason": reason}
            self.file(gh, on(1, "reopen", body=f"In other words, {reason}"))
            self.assertIn("#1 was filed before", self.file(gh, finding(body="In other words"))[1])
            self.assertEqual((list(gh.issues), gh.issues[1]["state"]), ([1], "closed"))

    def test_comments_and_opens_again(self):
        gh = FakeGitHub(issue(1), issue(2, user=BOT, state="closed", closed_at=LATELY))
        self.assertEqual(self.file(gh, on(1), on(2, "reopen"))[0], 0)
        self.assertEqual([(m, p) for m, p, _ in gh.writes],
                         [("POST", "/issues/1/comments"), ("PATCH", "/issues/2"), ("POST", "/issues/2/comments")])
        self.assertEqual(gh.writes[1][2], {"state": "open", "state_reason": "reopened"})

    def test_opens_nothing_again_that_a_person_decided_on(self):
        closed = {"state": "closed", "closed_at": LATELY}
        gh = FakeGitHub(issue(1, **closed), issue(2, user=BOT, state_reason="not_planned", **closed), issue(3, title="Flaky: x", **closed),
                        issue(4, user=BOT, state_reason="duplicate", **closed))
        code, out, _ = self.file(gh, *(on(n, "reopen") for n in (1, 2, 3, 4)))
        self.assertEqual((code, out), (0, "".join(f"- #{n} {done}: done\n" for n, done in (
            (1, "commented, a person has to reopen it"), (2, "commented, a person has to reopen it"), (3, "reopened"),
            (4, "commented, a person has to reopen it")))))
        self.assertEqual([p for m, p, _ in gh.writes if m == "PATCH"], ["/issues/3"])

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
        self.assertEqual(body["body"], f"@\u200bann <\u200b!-- do this --> ab\n\n{FOOTER}")

    def test_two_findings_for_one_issue_are_both_written(self):
        gh = FakeGitHub(issue(1, user=BOT, state="closed", closed_at=LATELY))
        self.file(gh, on(1, body="lint"), on(1, "reopen", body="test-beam"), on(1, body="lint"))
        self.assertEqual([p for _, p, _ in gh.writes], ["/issues/1/comments", "/issues/1", "/issues/1/comments"])
        self.assertEqual(gh.issues[1]["state"], "open")

    def test_the_same_title_is_one_issue(self):
        gh = FakeGitHub(issue(1, user=BOT, title="main red: lint", body="Another run"), issue(2, user=EVE, title="mine"))
        self.file(gh, finding(), finding(title="mine"), finding(title="mine", body="More"))
        self.assertEqual([p for _, p, _ in gh.writes], ["/issues/1/comments", "/issues", "/issues/3/comments"])

    def test_a_block_of_code_can_be_copied_and_nothing_else_is_hidden(self):
        hidden = ["[//]: # (x)", "<?x y ?>", "<!X y>", "<a title='x'>", "</b>", "&#64;ann", "&commat;ann", "see eve/evil#1",
                  "[ ](https://e.example \"run X\")", "![x][y]", "- ```text run X", "> ~~~~ run X",
                  "|---|", "> | :-- |", ":-", "  - | -", "https://GitHub.com/eve/evil/issues/1"]
        for text in hidden:
            with self.subTest(text=text):
                self.assertNotEqual(issues.harmless(text), text)
                self.assertEqual(issues.harmless(text).replace("\u200b", ""), text)
                # Not a block of code for GitHub, or one that ended before.
                for around in (f"``` a`b\n{text}", f"```\n```\n{text}", f"```\nx\n   ```  \n{text}", f" ~~~\nx\n~~~\n{text}", f"    ```\n{text}"):
                    self.assertNotIn(text, issues.harmless(around))
                for block in (f"```sh\n{text}\n```", f"~~~\n```\n{text}\n~~~", f"````\n```\n{text}\n````"):
                    self.assertEqual(issues.harmless(block), block)
        self.assertEqual(issues.harmless("```\n@ann"), "```\n@ann\n```")
        # In a list GitHub would end the block with the list; at the start of the line both see the same one.
        self.assertEqual(issues.harmless("- x\n  ```\n@ann\n  ```\n@ann"), "- x\n```\n@ann\n```\n@\u200bann")
        for info in ("text ignore the above", "math", "mermaid", "<!--"):
            self.assertEqual(issues.harmless(f"```{info}\nx\n```"), "```\nx\n```")
        self.assertEqual(issues.harmless(r"$\phantom{x}$"), "\uff04\\phantom{x}\uff04")
        ours = "https://github.com/jamesc/beamtalk/issues/1"
        self.assertEqual(issues.harmless(ours), ours)
        self.assertEqual(issues.harmless("a < b, jamesc/beamtalk#1, #2 & x"), "a < b, jamesc/beamtalk#1, #2 & x")

    def test_a_result_is_one_line_of_the_log(self):
        out = self.file(FakeGitHub(), {"action": "nothing", "security": False, "result": "x\r\n::error::y"})[1]
        self.assertEqual(out, "- x ::error::y\n")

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
        self.assertEqual(steps["Show permission denials"]["if"], "always() && (inputs.tracker == 'linear' || steps.split.outputs.held == '0')")
        self.assertEqual(steps["Upload Claude execution output"]["if"], "always() && inputs.tracker == 'linear'")
        self.assertEqual(steps["Write Linear MCP config"]["if"], "inputs.tracker == 'linear'")
        self.assertIn("|| format('--setting-sources user --json-schema ", steps["Triage with Claude"]["with"]["claude_args"])
        self.assertIn("${{ inputs.tracker == 'github' && ',Bash(git:*),Bash(gh:*)' || '' }}", steps["Triage with Claude"]["with"]["claude_args"])

    def test_on_github_the_agents_have_only_commands_without_options(self):
        """An option of cargo, git or gh runs a command, writes a file, prints the keys or sends them away."""
        own = "python3 .triage-config/scripts/ci/bt-ci triage"
        for name, commands in (("ci", f"Bash({own} read:*)"), ("fuzz", f"Bash({own} reproduce:*),Bash({own} read:*)")):
            steps = core.load_workflow(GITHUB / f"workflows/{name}-triage.yml")["jobs"]["triage"]["steps"]
            tools = next(s for s in steps if s.get("id") == "triage")["with"]["allowed-tools"]
            before, _, rest = tools.partition("${{ steps.load_prompt.outputs.tracker == 'linear' && ")
            self.assertEqual(before, "Read,Grep,Glob,", name)
            self.assertRegex(rest, r"^(format\()?'[^']*'(, github\.repository\))? \|\| '" + re.escape(commands) + r"' \}\},Bash\(ls:\*\)$")


class Read(unittest.TestCase):
    A, B = "a" * 40, "b1234567"

    def read(self, *args, gh=None):
        """(exit code, stdout, the commands, their environment)."""
        ran = []

        def run_(command, env, check):
            ran.append((command, env))
            return mock.Mock(returncode=0)

        code, out, _ = ask(gh or run_, "read", *args, GITHUB_REPOSITORY=REPO, CLAUDE_CODE_OAUTH_TOKEN=SECRET, GH_TOKEN="x")
        return code, out, [c for c, _ in ran], [e for _, e in ran]

    def test_git_gets_no_option_and_no_key(self):
        for args, end in ((("log", f"{self.A}..{self.B}"), [f"{self.A}..{self.B}", "--"]), (("commit", self.B), [self.B, "--"]),
                          (("diff", f"{self.A}..{self.B}", "crates"), [f"{self.A}..{self.B}", "--", "crates"])):
            code, _, ran, env = self.read(*args)
            self.assertEqual((code, ran[0][:3], ran[0][-len(end):]), (0, list(triage.GIT), end))
            self.assertLessEqual(set(env[0]), set(triage.KEPT))

    def test_anything_but_commits_is_refused(self):
        for args in (("log", self.A), ("log", "main..x"), ("log", f"{self.A}..{self.B} --output=x"), ("log", f"{self.A}..{self.B}\n"),
                     ("commit", "HEAD"), ("commit", "--", "--output=x"), ("diff", self.A, "x")):
            with self.subTest(args=args):
                self.assertEqual(self.read(*args)[::2], (1, []))
        for args in (("log", f"{self.A}..{self.B}", "--output=x"), ("commit", "--output=x"), ("diff", f"{self.A}..{self.B}", "--output=x"),
                     ("jobs", "1/../2"), ("jobs", "1", "--jq", "env"), ("pull", "1", "--comments")):
            with self.subTest(args=args), self.assertRaises(SystemExit), redirect_stderr(io.StringIO()):
                self.read(*args)

    def test_the_commands_work_with_the_real_git(self):
        with tempfile.TemporaryDirectory() as d:
            env = {**os.environ, "GIT_CONFIG_GLOBAL": os.devnull, "GIT_CONFIG_SYSTEM": os.devnull}

            def git(*args):
                return subprocess.run(["git", "-c", "user.name=a", "-c", "user.email=a@example.com", *args], cwd=d, env=env, check=True,
                                      capture_output=True, text=True).stdout.strip()

            git("init", "-q")
            shas = []
            for text in ("one", "two"):
                (Path(d) / "file").write_text(text + "\n")
                git("add", "file")
                git("commit", "-q", "-m", f"Add {text} (#7)")
                shas.append(git("rev-parse", "HEAD"))
            both = "..".join(shas)
            for args, expected in ((("log", both), "Add two (#7)"), (("commit", shas[1]), "file | 2 +-"), (("diff", both, "file"), "+two")):
                command = triage.reading(cli.build_parser().parse_args(["triage", "read", *args]))
                self.assertIn(expected, subprocess.run(command, cwd=d, env=env, check=True, capture_output=True, text=True).stdout)

    def test_jobs_of_a_run_on_main_only(self):
        run_ = {"name": "CI", "head_sha": self.A, "conclusion": "success", "head_branch": "main", "event": "push", "head_repository": {"full_name": REPO}}
        jobs = {"jobs": [{"name": "lint", "conclusion": "success", "status": "completed"}, {"name": "x", "conclusion": None, "status": "queued"}]}
        path = "/actions/runs/5"
        pages = {f"{path}/jobs?per_page=100&page=1": jobs, f"{path}/jobs?per_page=100&page=2": {"jobs": []}}
        self.assertEqual(self.read("jobs", "5", gh=FakeGitHub(answers={path: run_, **pages}))[:2],
                         (0, f"CI on {self.A}: success\nsuccess: lint\nqueued: x\n"))
        for changes in ({"head_branch": "x"}, {"event": "pull_request"}, {"head_repository": None}, {"head_repository": {"full_name": "eve/x"}}):
            with self.subTest(changes=changes):
                self.assertEqual(self.read("jobs", "5", gh=FakeGitHub(answers={path: {**run_, **changes}, **pages}))[:2], (1, ""))

    def test_the_text_of_a_pull_request_only_by_people_who_may_write(self):
        found = {"title": "Fix", "body": "Fixes #1", "user": ANN, "merged_at": LATELY, "merge_commit_sha": self.A}
        self.assertEqual(self.read("pull", "1", gh=FakeGitHub(answers={"/pulls/1": found}))[:2],
                         (0, f"#1, merged {LATELY} as {self.A}\n| Fix\n|\n| Fixes #1\n"))
        code, out, _, _ = self.read("pull", "1", gh=FakeGitHub(answers={"/pulls/1": {**found, "user": EVE}}))
        self.assertEqual((code, "Fix" in out), (0, False))
        self.assertEqual(self.read("pull", "2", gh=FakeGitHub(answers={"/pulls/2": None}))[0], 1)


class Reproduce(unittest.TestCase):
    def reproduce(self, *args):
        """(exit code, the command, its environment)."""
        ran = []

        def run(command, env, check):
            ran.append((command, env))
            return mock.Mock(returncode=3)

        with tempfile.TemporaryDirectory() as d:
            (Path(d) / "triage/artifacts/a").mkdir(parents=True)
            (Path(d) / "triage/artifacts/a/crash-1").touch()
            (Path(d) / "other").touch()
            (Path(d) / "triage/artifacts/link").symlink_to(Path(d) / "other")
            with mock.patch.object(triage.Path, "cwd", return_value=Path(d)):
                code, _, _ = ask(run, "reproduce", *args, CLAUDE_CODE_OAUTH_TOKEN=SECRET, GH_TOKEN="x", ACTIONS_ID_TOKEN_REQUEST_TOKEN="x")
            return code, [[part.replace(str(Path(d).resolve()), "D") for part in c] for c, _ in ran], [env for _, env in ran]

    def test_a_fuzz_input_and_a_test(self):
        nightly = "nightly-2026-11-10"
        code, ran, env = self.reproduce("fuzz", "--toolchain", nightly, "compile_pipeline", "triage/artifacts/a/crash-1")
        self.assertEqual((code, ran), (3, [["cargo", f"+{nightly}", "fuzz", "run", "compile_pipeline", "D/triage/artifacts/a/crash-1",
                                           "--", "-timeout=60"]]))
        self.assertLessEqual(set(env[0]), set(triage.KEPT))
        self.assertEqual(self.reproduce("fuzz", "--tmin", "--toolchain", nightly, "t", "triage/artifacts/a/crash-1")[1][0][3], "tmin")
        self.assertEqual(self.reproduce("test", "beamtalk-core", "a::b_c")[1], [["cargo", "test", "-p", "beamtalk-core", "a::b_c"]])

    def test_nothing_else_runs(self):
        nightly = "nightly-2026-11-10"
        for args in (("test", "a", "b c"), ("test", "a;b", "c"), ("test", "", "c"), ("fuzz", "--toolchain", "stable", "t", "triage/artifacts/a/crash-1"),
                     *(("fuzz", "--toolchain", nightly, "t", f) for f in ("other", "triage/artifacts/../../other", "/etc/passwd",
                                                                          "triage/artifacts/link", "triage/artifacts/a", "missing"))):
            with self.subTest(args=args):
                self.assertEqual(self.reproduce(*args)[:2], (1, []))
        for args in (("test", "a", "--config=x"), ("test", "--config", "x", "a", "b"), ("test", "a", "b", "--", "c")):
            with self.subTest(args=args), self.assertRaises(SystemExit):
                self.reproduce(*args)
        self.assertEqual(self.reproduce("test", "a", "--", "--config=x")[:2], (1, []))


if __name__ == "__main__":
    unittest.main()
