# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""A stand-in for `gh api repos/<repo>/…` with made-up issues: the helper the issue tests share (BT-7559)."""

import json
import subprocess
from typing import Any
from urllib.parse import unquote

REPO = "jamesc/shelf"
ANN = {"login": "ann", "type": "User"}  # may write
BEN = {"login": "ben", "type": "User"}  # has the role Triage: may label, may not write
EVE = {"login": "eve", "type": "User"}  # a stranger
BOT = {"login": "github-actions[bot]", "type": "Bot"}
ROLES = {"ann": "write", "ben": "read"}


def labelled(name: str, actor: Any) -> dict[str, Any]:
    return {"event": "labeled", "label": {"name": name}, "actor": actor}


def said(user: Any, body: str | None, at: str = "2026-12-30T10:00:00Z") -> dict[str, Any]:
    return {"user": user, "body": body, "created_at": at}


def issue(number: int, **changes: Any) -> dict[str, Any]:
    base = {"number": number, "title": f"Issue {number}", "body": "Text", "user": ANN, "state": "open", "labels": [],
            "closed_at": None, "comments": 0, "html_url": f"https://github.com/{REPO}/issues/{number}"}
    return {**base, **changes}


class FakeGitHub:
    """Call it in place of subprocess.run. `writes` has every request that changes something."""

    def __init__(self, *issues: dict[str, Any], labels: tuple[str, ...] = (), lists: dict[str, list[Any]] | None = None,
                 broken: str = "", answers: dict[str, Any] | None = None) -> None:
        self.issues = {i["number"]: i for i in issues}
        self.labels = [{"name": n} for n in labels]
        self.lists = lists or {}  # "/issues/1/timeline" -> entries
        self.broken = broken
        self.answers = answers or {}  # "/pulls/1" -> what isn't a list, also with its query
        self.asked: list[str] = []
        self.writes: list[tuple[str, str, Any]] = []

    def __call__(self, cmd: list[str], input: str | None = None, **_options: Any) -> Any:
        prefix = f"repos/{REPO}"
        assert cmd[:2] == ["gh", "api"] and cmd[2].startswith(prefix), cmd
        path, method = cmd[2][len(prefix):], cmd[cmd.index("-X") + 1]
        self.asked.append(f"{method} {path}")
        if self.broken and self.broken in path:
            return subprocess.CompletedProcess(cmd, 1, "", "gh: Server Error (HTTP 502)")
        if method == "GET":
            answer = self.read(path)
        else:
            body = json.loads(input or "null")
            self.writes.append((method, path, body))
            answer = self.write(path, body)
        if answer is None:
            return subprocess.CompletedProcess(cmd, 1, "", "gh: Not Found (HTTP 404)")
        return subprocess.CompletedProcess(cmd, 0, json.dumps(answer), "")

    def write(self, path: str, body: Any) -> Any:
        if path == "/labels":
            self.labels.append({"name": body["name"]})
            return body
        if path == "/issues":
            number = max(self.issues, default=0) + 1
            self.issues[number] = issue(number, title=body["title"], body=body["body"], user=BOT)
            return self.issues[number]
        if path.endswith("/comments"):
            self.lists.setdefault(path, []).append(said(BOT, body["body"]))
        elif body.get("state"):
            self.issues[int(path.split("/")[2])] |= body
        return {}

    def read(self, path: str) -> Any:
        if path in self.answers:
            return self.answers[path]
        path, _, query = path.partition("?")
        if path.startswith("/collaborators/"):
            role = ROLES.get(unquote(path.split("/")[2]))
            return {"permission": role} if role else None
        if path == "/labels":
            entries: list[Any] = self.labels
        elif path == "/issues":
            asked = dict(p.split("=") for p in query.split("&"))
            entries = [i for i in self.issues.values() if asked.get("state") in ("all", i["state"])
                       and ("creator" not in asked or (i["user"] or {}).get("login") == unquote(asked["creator"]))]
        elif path.count("/") == 2:
            return self.issues.get(int(path.split("/")[2]))
        else:
            entries = self.lists.get(path, [])
            if entries is None:
                return None
        page = int(query.rsplit("page=", 1)[1])
        return entries[(page - 1) * 100:page * 100]
