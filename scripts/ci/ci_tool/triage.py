# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci triage`: what ci-triage.yml and fuzz-triage.yml need when our issues are on GitHub (BT-7559).

The agent reads logs that anybody's merged code can write to, and what it says would be public. So it
gets no right to write. It answers with findings (SCHEMA), `split` holds back what must not be public,
and `file`, in a job without an agent, checks each finding again and files it.

  prompt FILE                     the prompt without the parts for the other tracker
  schema                          the JSON schema of the agent's answer
  known --out FILE                the issues that a failure can already be in, for the agent to read:
                                  open ones and those closed in the last days. Only issues and comments
                                  by people who may write to the repository and by our own workflows
  reproduce fuzz TARGET FILE      run one fuzz input (--tmin: make it smaller) or one test, without the keys
  reproduce test CRATE NAME       of this job and with no other argument: with free arguments cargo runs any command
  read log A..B | commit SHA      what happened in the repository, for the agent: it gets neither `git` nor
  read diff A..B PATH             `gh`, as an option of theirs writes files (`git log --output`), prints the
  read jobs RUN | pull NUMBER     keys (`gh --jq env`) or sends them away (`gh api --hostname`)
  read comments NUMBER            the comments of an issue that `known` gives only the number of
  split --execution FILE          the agent's findings into $GITHUB_OUTPUT: `findings`, without those
                                  about security, and `held`, their number
  file --run-url U --workflow W   file, comment or reopen, from the findings in $FINDINGS; exits 1 if
       --held N                   $HELD_BACK findings were held back, so that somebody looks

The keys that `split` looks for are those that got into a text by accident. It is no protection from an
agent that wants to hide one, so the agent must not get at a key in the first place.

What is written ends with a line that names the triaged run. So the same findings are never filed twice, and
a run opens an issue again only once, also if the agent is asked a second time and answers in other words.
Only a new title gets past that: then the agent has to see in `known` that the failure has an issue.
"""

import argparse
import base64
import json
import os
import re
import subprocess
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Any, Sequence

from . import core, issues
from .issues import IssueError, Repo, by_bot, harmless, plain

Json = Any

CLOSED_DAYS = 7
MAX_FINDINGS = 10
MAX_TITLE = 200
MAX_RESULT = 1_000
MAX_BODY = 20_000
MAX_KNOWN_BODY = 2_000
MAX_COMMENTS = 20
MAX_ANSWER = 100_000  # a single variable of the environment takes 128 KiB

ACTIONS = ("file", "comment", "reopen", "nothing")
TYPES = ("Bug", "Task")
FIELDS: dict[str, Json] = {
    "action": {"enum": list(ACTIONS), "description": "file: a failure without a known issue, also when its cause is unclear. "
               "comment, reopen: a known issue. nothing: this run is covered already"},
    "security": {"type": "boolean"},
    "result": {"type": "string", "maxLength": MAX_RESULT, "description": "One line for the summary: the job, its class, what was done"},
    "issue": {"type": "integer", "description": "For comment and reopen: the number of the known issue"},
    "title": {"type": "string", "maxLength": MAX_TITLE, "description": "For file"},
    "body": {"type": "string", "maxLength": MAX_BODY, "description": "For file, comment and reopen: Markdown"},
    "type": {"enum": list(TYPES), "description": "For file"},
    "area": {"enum": list(issues.AREAS), "description": "For file"},
    "size": {"enum": list(issues.SIZES), "description": "For file"},
    "priority": {"type": "integer", "description": "For file: 1 urgent, 2 high, 3 medium, 4 low"},
}
SCHEMA: Json = {
    "type": "object", "required": ["findings"], "additionalProperties": False,
    "properties": {"findings": {"type": "array", "minItems": 1, "maxItems": MAX_FINDINGS, "items": {
        "type": "object", "required": ["action", "security", "result"], "additionalProperties": False, "properties": FIELDS}}},
}

BLOCK_RE = re.compile(r"<!-- (?:tracker: (\w+)|(/tracker)) -->")
KEY_RE = re.compile(r"sk-ant-[A-Za-z0-9]{3}|\bgh[a-z]_[A-Za-z0-9]{16}|\bgithub_pat_[A-Za-z0-9]{10}|\blin_(?:api|oauth)_[A-Za-z0-9]{10}|-----BEGIN [A-Z ]*PRIVATE KEY"
                    r"|\bAKIA[0-9A-Z]{16}|\beyJ[A-Za-z0-9_-]{10,}\.eyJ")


def prompt_for(text: str, tracker: str) -> str:
    """The prompt with the lines of the blocks for `tracker`, and without those for another one."""
    kept: list[str] = []
    block: str | None = None
    for line in text.splitlines():
        mark = BLOCK_RE.fullmatch(line.strip())
        if not mark:
            if block in (None, tracker):
                kept.append(line)
            continue
        if mark.group(2):
            if block is None:
                raise IssueError("the prompt ends a tracker block that it didn't begin")
            block = None
        elif block is not None or mark.group(1) not in issues.TRACKERS:
            raise IssueError(f"the prompt has a wrong tracker block: {line.strip()}")
        else:
            block = mark.group(1)
    if block is not None:
        raise IssueError(f"the prompt doesn't end its block for {block}")
    return "\n".join(kept) + "\n"


# ─── What is known already ──────────────────────────────────────────────────


def closed_lately(issue: Json, now: datetime) -> bool:
    closed = issue.get("closed_at")
    return bool(closed) and now - datetime.fromisoformat(closed) <= timedelta(days=CLOSED_DAYS)


def closed_since(now: datetime) -> str:
    """The query for the issues that `closed_lately` can be true for."""
    return f"state=closed&since={(now - timedelta(days=CLOSED_DAYS)).strftime('%Y-%m-%dT%H:%M:%SZ')}"


def known_issues(repo: Repo, now: datetime) -> tuple[list[Json], int]:
    """(the issues an agent may read, how many were left out since a stranger wrote them)."""
    found = [*repo.pages("/issues?state=open"),
             *(i for i in repo.pages(f"/issues?{closed_since(now)}") if closed_lately(i, now))]
    known, strangers = [], 0
    for issue in found:
        if "pull_request" in issue:
            continue
        if not issues.stays(repo, issue["user"]):
            strangers += 1
            continue
        entry = {"number": issue["number"], "title": plain(issue["title"]), "state": issue["state"],
                 "closed_at": issue.get("closed_at"), "labels": issues.label_names(issue),
                 "body": plain(issue.get("body") or "")[:MAX_KNOWN_BODY]}
        # Triage comments mostly on what it filed. For the others, asking would take a request for each issue.
        if issue.get("comments") and (by_bot(issue["user"]) or issue["title"].startswith("Flaky:")):
            entry["comments"] = [{"at": c["created_at"], "body": plain(c["body"] or "")[:MAX_KNOWN_BODY]}
                                 for c in comments_that_stay(repo, issue["number"])]
        elif issue.get("comments"):
            entry["comments_not_shown"] = issue["comments"]
        known.append(entry)
    return known, strangers


def comments_that_stay(repo: Repo, number: int) -> list[Json]:
    """The last comments of an issue by people who may write here and by our own workflows."""
    return [c for c in repo.pages(f"/issues/{number}/comments") if issues.stays(repo, c["user"])][-MAX_COMMENTS:]


# ─── The agent's answer ─────────────────────────────────────────────────────


def answer_in(messages: Json) -> Json:
    """The structured answer in Claude's execution file, a list of messages that ends with the result."""
    results = [m for m in messages if isinstance(m, dict) and m.get("type") == "result"] if isinstance(messages, list) else []
    if not results or not isinstance(results[-1].get("structured_output"), dict):
        raise IssueError("the agent gave no structured answer")
    return results[-1]["structured_output"]


def checked(answer: Json) -> list[Json]:
    """The findings, or an IssueError for anything that isn't as SCHEMA and the actions need it.

    The messages name no text of a finding: they end up in a public log."""
    findings = answer.get("findings") if isinstance(answer, dict) else None
    if not isinstance(findings, list):
        raise IssueError("the answer has no list of findings")
    if not findings:  # it is only asked about a run that failed
        raise IssueError("the answer has no finding")
    if len(findings) > MAX_FINDINGS:
        raise IssueError(f"the answer has {len(findings)} findings, more than {MAX_FINDINGS}")
    for number, finding in enumerate(findings, 1):
        wrong = wrong_field(finding)
        if wrong:
            raise IssueError(f"finding {number}: {wrong} is missing or wrong")
    return findings


def wrong_field(finding: Json) -> str | None:
    if not isinstance(finding, dict) or set(finding) - set(FIELDS):
        return "a field"

    def text(name: str, longest: int) -> bool:
        value = finding.get(name)
        return isinstance(value, str) and 0 < len(value.strip()) and len(value) <= longest

    action = finding.get("action")
    rules = {"action": action in ACTIONS, "security": isinstance(finding.get("security"), bool), "result": text("result", MAX_RESULT)}
    if action in ("file", "comment", "reopen"):
        rules["body"] = text("body", MAX_BODY)
    if action in ("comment", "reopen"):
        rules["issue"] = type(finding.get("issue")) is int and finding["issue"] > 0
    if action == "file":
        rules |= {"title": text("title", MAX_TITLE), "type": finding.get("type") in TYPES,
                  "area": finding.get("area") in issues.AREAS, "size": finding.get("size") in issues.SIZES,
                  "priority": type(finding.get("priority")) is int and 1 <= finding["priority"] <= 4}
    return next((name for name, right in rules.items() if not right), None)


def has_key(findings: list[Json], secrets: Sequence[str]) -> bool:
    """Whether a text has something that looks like a key, or one of `secrets`, also in base64 or hex."""
    text = "\n".join(plain(value) for finding in findings for value in finding.values() if isinstance(value, str))
    packed = re.sub(r"\s", "", text)
    if KEY_RE.search(text) or KEY_RE.search(packed):
        return True
    for secret in filter(None, secrets):
        raw = secret.encode()
        # The three ways a text can stand in base64, without the characters that depend on its neighbours.
        forms = [base64.b64encode(b"\0" * n + raw).decode()[4 if n else 0:-4] for n in range(3)]
        if any(form in packed for form in (secret, raw.hex(), raw.hex().upper(), secret[::-1], *forms)):
            return True
    return False


def split(answer: Json, secrets: Sequence[str]) -> tuple[list[Json], int]:
    """(the findings that may be public, how many are held back). Raises if a text has a key."""
    findings = checked(answer)
    if has_key(findings, secrets):
        raise IssueError("the answer has something that looks like a key, so none of it is used")
    public = [f for f in findings if not f["security"]]
    if len(json.dumps({"findings": public}).encode()) > MAX_ANSWER:
        raise IssueError("the answer is too long")
    return public, len(findings) - len(public)


# ─── Filing ─────────────────────────────────────────────────────────────────


def to_file(answer: Json, held: int) -> list[Json]:
    """The findings to file: none if all of them were held back, so that `file` gets to say that."""
    return [] if held and answer == {"findings": []} else checked(answer)


def file_findings(repo: Repo, findings: list[Json], workflow: str, run_url: str, now: datetime) -> tuple[list[str], list[str]]:
    """(a line for each finding that was filed, a line for each that could not be)."""
    footer = f"_Automated triage by {workflow} for {run_url}_"
    own = issues.by_workflows(repo) + issues.by_workflows(repo, closed_since(now))
    done, failed = [], []
    for finding in findings:
        try:
            done.append(file_one(repo, finding, footer, own, now))
        except (IssueError, core.GhError) as e:
            failed.append(str(e))
    return done, failed


def file_one(repo: Repo, finding: Json, footer: str, own: list[Json], now: datetime) -> str:
    action = finding["action"]
    result = " ".join(harmless(finding["result"]).split())
    if action == "nothing":
        return result
    body = f"{harmless(finding['body'])}\n\n{footer}"
    if action == "file":
        title = " ".join(harmless(finding["title"]).split())
        alike = [i for i in own if i["title"] == title]
        # The same words, or by this run and closed since: then the agent may say it in other words now.
        before = next((i for i in alike if same(i.get("body"), body) or i["state"] == "closed" and by_run(i, footer)), None)
        if before:
            return f"#{before['number']} was filed before: {result}"
        there = next((i for i in alike if i["state"] == "open"), None)
        if there:
            return comment_on(repo, there["number"], body, "has this title already, commented", result)
        labels = [finding["area"], finding["size"], f"P{finding['priority']}", "needs-spec"]
        made = repo.call("/issues", "POST", {"title": title, "body": body, "type": finding["type"], "labels": labels})
        own.append({"number": made["number"], "title": title, "body": body, "state": "open", "user": made["user"]})
        return f"#{made['number']} filed: {result}"
    number = finding["issue"]
    issue = repo.call(f"/issues/{number}")
    if issue is None or "pull_request" in issue or not issues.stays(repo, issue["user"]) \
            or not (issue["state"] == "open" or closed_lately(issue, now)):
        raise IssueError(f"#{number} is not an issue that triage may write to")
    if action == "comment" or issue["state"] == "open":
        return comment_on(repo, number, body, "commented", result)
    # What a person wrote, or closed as not planned or a duplicate, a person opens again.
    if issue.get("state_reason") not in (None, "completed") or not (by_bot(issue["user"]) or issue["title"].startswith("Flaky:")):
        return comment_on(repo, number, body, "commented, a person has to reopen it", result)
    # Closed after this run filed it or commented: a person has looked at it since, so a repeated run leaves it closed.
    if by_run(issue, footer) or any(by_run(c, footer) and c["created_at"] < (issue.get("closed_at") or "")
                                    for c in repo.pages(f"/issues/{number}/comments")):
        return comment_on(repo, number, body, "commented, closed since this run was here, so it stays closed", result)
    repo.call(f"/issues/{number}", "PATCH", {"state": "open", "state_reason": "reopened"})
    return comment_on(repo, number, body, "reopened", result)


def by_run(text: Json, footer: str) -> bool:
    """Whether the triaged run that `footer` names wrote this issue or comment."""
    return by_bot(text["user"]) and (text.get("body") or "").rstrip().endswith(footer)


def same(there: str | None, body: str) -> bool:
    return (there or "").replace("\r\n", "\n").strip() == body.strip()


def comment_on(repo: Repo, number: int, body: str, done: str, result: str) -> str:
    if any(by_bot(c["user"]) and same(c["body"], body) for c in repo.pages(f"/issues/{number}/comments")):
        return f"#{number} has the comment already: {result}"
    repo.call(f"/issues/{number}/comments", "POST", {"body": body})
    return f"#{number} {done}: {result}"


# ─── Reading ────────────────────────────────────────────────────────────────


SHA = "[0-9a-f]{7,40}"
RANGE_RE = re.compile(rf"{SHA}\.\.{SHA}")
SHA_RE = re.compile(SHA)
GIT = ("git", "--no-pager", "--literal-pathspecs")
SHOWN = ("--no-ext-diff", "--no-textconv", "--no-color")
MAX_COMMITS = 300


def reading(args: argparse.Namespace) -> list[str]:
    """The git command for `read log`, `commit` or `diff`. Nothing in the arguments can be an option of git."""
    revision = args.commit if args.what == "commit" else args.range
    if not (SHA_RE if args.what == "commit" else RANGE_RE).fullmatch(revision):
        raise IssueError("a commit is 7 to 40 hex digits, and a range is two of them with .. between")
    if args.what == "log":
        return [*GIT, "log", "--no-color", f"--max-count={MAX_COMMITS}", "--format=%h %cI %s", revision, "--"]
    if args.what == "commit":
        return [*GIT, "show", *SHOWN, "--stat=200", "--format=%H%ncommitted %cI%n%n%B", revision, "--"]
    return [*GIT, "diff", *SHOWN, revision, "--", args.path]


def jobs_of(repo: Repo, number: int) -> list[str]:
    run_ = repo.call(f"/actions/runs/{number}")
    if run_ is None or run_["head_branch"] != "main" or run_["event"] == "pull_request" \
            or (run_["head_repository"] or {}).get("full_name") != repo.name:
        raise IssueError(f"{number} is no run of main")
    lines, page = [f"{plain(run_['name'])} on {run_['head_sha']}: {run_['conclusion']}"], 1
    while jobs := (repo.call(f"/actions/runs/{number}/jobs?per_page=100&page={page}") or {}).get("jobs"):
        lines += [f"{job['conclusion'] or job['status']}: {plain(job['name'])}" for job in jobs]
        page += 1
    return lines


def pull(repo: Repo, number: int) -> list[str]:
    """A pull request's title and text, if its author may write here. Never the comments, which anybody writes."""
    found = repo.call(f"/pulls/{number}")
    if found is None:
        raise IssueError(f"there is no pull request {number}")
    merged = f"merged {found['merged_at']} as {found['merge_commit_sha']}" if found.get("merged_at") else "not merged"
    if not issues.stays(repo, found["user"]):
        return [f"#{number}, {merged}, by somebody from outside: its text isn't shown"]
    return [f"#{number}, {merged}", *issues.quoted(found["title"]), "|", *issues.quoted(found.get("body"))]


def comments(repo: Repo, number: int) -> list[str]:
    lines = []
    for said in comments_that_stay(repo, number):
        lines += [f"{said['created_at']}, {issues.login_of(said['user'])}:", *issues.quoted(said["body"])]
    return lines or [f"#{number} has no comment by somebody who may write here"]


# ─── Reproducing ────────────────────────────────────────────────────────────


NAME_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_:-]*")
TOOLCHAIN_RE = re.compile(r"nightly-[0-9]{4}-[0-9]{2}-[0-9]{2}")
KEPT = ("PATH", "HOME", "LANG", "LC_ALL", "TMPDIR", "CARGO_HOME", "RUSTUP_HOME", "CARGO_INCREMENTAL", "CARGO_TERM_COLOR")


def reproduction(args: argparse.Namespace, root: Path) -> list[str]:
    """The one command that the arguments stand for. Nothing in them can be an option of cargo or a path elsewhere."""
    if args.what == "test":
        if not (NAME_RE.fullmatch(args.crate) and NAME_RE.fullmatch(args.name)):
            raise IssueError("a crate and a test have only letters, digits, _, : and -")
        return ["cargo", "test", "-p", args.crate, args.name]
    if not (NAME_RE.fullmatch(args.target) and TOOLCHAIN_RE.fullmatch(args.toolchain)):
        raise IssueError("the target or the toolchain is no name of one")
    file, artifacts = (root / args.file).resolve(), (root / "triage/artifacts").resolve()
    if not file.is_file() or not file.is_relative_to(artifacts):
        raise IssueError("the input is no file in triage/artifacts")
    command = ["cargo", f"+{args.toolchain}", "fuzz", "tmin" if args.tmin else "run", args.target, str(file)]
    return [*command, "--", "-timeout=60"]


# ─── CLI ────────────────────────────────────────────────────────────────────


def add_arguments(parser: argparse.ArgumentParser) -> None:
    sub = parser.add_subparsers(dest="cmd", required=True)
    sub.add_parser("prompt").add_argument("file")
    sub.add_parser("schema")
    known = sub.add_parser("known")
    known.add_argument("--out", required=True)
    what = sub.add_parser("reproduce").add_subparsers(dest="what", required=True)
    fuzz = what.add_parser("fuzz")
    fuzz.add_argument("target")
    fuzz.add_argument("file")
    fuzz.add_argument("--toolchain", required=True)
    fuzz.add_argument("--tmin", action="store_true")
    test = what.add_parser("test")
    test.add_argument("crate")
    test.add_argument("name")
    look = sub.add_parser("read").add_subparsers(dest="what", required=True)
    look.add_parser("log").add_argument("range")
    look.add_parser("commit").add_argument("commit")
    diff = look.add_parser("diff")
    diff.add_argument("range")
    diff.add_argument("path")
    look.add_parser("jobs").add_argument("number", type=int)
    look.add_parser("pull").add_argument("number", type=int)
    look.add_parser("comments").add_argument("number", type=int)
    part = sub.add_parser("split")
    part.add_argument("--execution", required=True)
    part.add_argument("--github-output", default=os.environ.get("GITHUB_OUTPUT"))
    write = sub.add_parser("file")
    write.add_argument("--workflow", required=True)
    write.add_argument("--run-url", required=True)
    write.add_argument("--held", required=True, type=int)
    for p in (known, write):
        p.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY") or issues.DEFAULT_REPO)


def run(args: argparse.Namespace, gh: core.GhRunner = subprocess.run, now: datetime | None = None) -> int:
    now = now or datetime.now(timezone.utc)
    try:
        if args.cmd == "prompt":
            core.out(prompt_for(Path(args.file).read_text(encoding="utf-8"), issues.tracker()).rstrip("\n"))
        elif args.cmd == "schema":
            core.out(json.dumps(SCHEMA, separators=(",", ":")))
        elif args.cmd == "known":
            known, strangers = known_issues(Repo(args.repo, gh), now)
            Path(args.out).write_text(json.dumps(known, indent=1, ensure_ascii=False), encoding="utf-8")
            core.out(f"{len(known)} known issues, {strangers} by others left out")
        elif args.cmd == "read" and args.what in ("jobs", "pull", "comments"):
            repo = Repo(os.environ.get("GITHUB_REPOSITORY") or issues.DEFAULT_REPO, gh)
            core.out(*{"jobs": jobs_of, "pull": pull, "comments": comments}[args.what](repo, args.number))
        elif args.cmd in ("read", "reproduce"):
            env = {name: value for name, value in os.environ.items() if name in KEPT}
            if args.cmd == "read":
                return int(gh(reading(args), env=env, check=False).returncode)
            return int(gh(reproduction(args, Path.cwd()), env=env, check=False).returncode)
        elif args.cmd == "split":
            answer = answer_in(json.loads(Path(args.execution).read_text(encoding="utf-8")))
            public, held = split(answer, [os.environ.get("CLAUDE_CODE_OAUTH_TOKEN", ""), os.environ.get("GH_TOKEN", "")])
            with open(args.github_output, "a", encoding="utf-8") as f:
                f.write(f"findings={json.dumps({'findings': public}, separators=(',', ':'))}\nheld={held}\n")
            core.out(f"{len(public)} findings, {held} held back")
        else:
            if args.held:  # first, so that it is said whatever goes wrong below
                core.err(f"::error::{args.held} of the findings must not be filed here. The owner looks at {args.run_url} "
                         "and triages it by hand (docs/development/issues.md, Rules for GitHub).")
            findings = to_file(json.loads(os.environ["FINDINGS"]), args.held)
            if any(f["security"] for f in findings) or has_key(findings, []):
                raise IssueError("a finding must not be public")
            done, failed = file_findings(Repo(args.repo, gh), findings, args.workflow, args.run_url, now)
            core.out(*(f"- {line}" for line in done))  # a line that begins with :: is a command to Actions
            core.err(*(f"::error::{line}" for line in failed))
            if failed or args.held:
                return core.EXIT_FAIL
    except (IssueError, core.GhError, OSError, ValueError) as e:
        core.err(f"::error::{e}")
        return core.EXIT_FAIL
    return core.EXIT_OK
