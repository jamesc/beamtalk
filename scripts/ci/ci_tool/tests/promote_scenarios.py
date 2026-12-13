# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""CLI scenarios for the promote-verify golden recording (BT-6054 batch 3).

Each scenario mutates the fake candidate (a `FakeGitHub` and a payload) and drives
`main(argv)` of a promote_verify module. `drive` returns exit code, stdout, stderr,
the `$GITHUB_OUTPUT` text (heredoc delimiters normalised) and the assets downloaded.
`golden_promote_verify.json` was recorded by driving the pre-port promote_verify.py
(at b291f1e); test_golden_promote_verify.py drives the ported module the same way.
"""

import contextlib
import io
import json
import os
import re
import tempfile
from typing import Any, Callable

from .test_promote_verify import IMAGE_REPO, OTHER_SHA, REPO, RUN_ID, SHA, FakeGitHub, good_manifest, good_payload


def _result(gh, p, value):
    p["result"] = value


def _manifest(**changes):
    def mutate(gh, p):
        gh.manifests[900].update(changes)
    return mutate


def _both(*fns):
    def mutate(gh, p):
        for fn in fns:
            fn(gh, p)
    return mutate


def _run(**changes):
    def mutate(gh, p):
        gh.runs[RUN_ID].update(changes)
    return mutate


def _tamper(gh, p):
    gh.files["install.sh"] = b"#!/bin/sh\necho owned\n"


SCENARIOS: dict[str, Callable[[FakeGitHub, dict[str, Any]], None]] = {
    "accepted": lambda gh, p: None,
    "result-failure": lambda gh, p: p.update(result="failure"),
    "result-inconclusive": lambda gh, p: p.update(result="inconclusive"),
    "unknown-result": lambda gh, p: p.update(result="maybe"),
    "tag-moved": lambda gh, p: gh.tags.update({"v0.6.0": OTHER_SHA}),
    "tag-deleted": lambda gh, p: gh.tags.clear(),
    "release-missing": lambda gh, p: gh.releases.clear(),
    "already-promoted": lambda gh, p: gh.releases["v0.6.0"].update(prerelease=False),
    "asset-tampered": _tamper,
    "asset-added": lambda gh, p: gh.files.update({"late.zip": b"x"}),
    "asset-removed": lambda gh, p: gh.files.pop("install.sh"),
    "wrong-run-id": lambda gh, p: p.update(run_id=RUN_ID + 1),
    "run-id-not-a-number": lambda gh, p: p.update(run_id="4242"),
    "run-other-version": _run(display_title="Gate · release · 0.5.0"),
    "run-off-main": _run(head_branch="feature"),
    "run-in-progress": _run(status="in_progress", conclusion=None),
    "run-failed": _run(conclusion="failure"),
    "run-older-than-prerelease": _run(created_at="2026-11-27T00:00:00Z"),
    "short-sha": lambda gh, p: p.update(sha="abc123"),
    "version-mismatch": lambda gh, p: p.update(version="0.7.0"),
    "no-vsix": lambda gh, p: p["assets"].pop("beamtalk-vscode-0.6.0.vsix"),
    "ide-image-null": lambda gh, p: p.update(ide_image=None),
    "ide-image-missing": lambda gh, p: p.pop("ide_image"),
    "ide-image-retagged": lambda gh, p: gh.images.update({SHA: "sha256:" + "d" * 64}),
    "manifest-other-tag": _manifest(tag="v0.7.0"),
    "manifest-unverified": _manifest(unverified=["install.sh"]),
    "manifest-selector": _manifest(source="selector"),
    "manifest-other-channel": _manifest(channel="nightly"),
    "manifest-no-sha": _manifest(sha=None),
    "no-artifact": lambda gh, p: gh.artifacts.update({RUN_ID: []}),
    "unreadable-manifest": lambda gh, p: gh.manifests.update({900: (None, "the zip is corrupt")}),
    "several-problems": _both(lambda gh, p: p.update(result="failure"), _tamper,
                              lambda gh, p: gh.tags.update({"v0.6.0": OTHER_SHA})),
}


def _normalise(text: str) -> str:
    return re.sub(r"EOF_[0-9a-f]{16}", "EOF_X", text)


def _normalise_usage(text: str) -> str:
    """argparse prints the program name; the old script's was its path, the tool's is `bt-ci ...`."""
    text = re.sub(r"(?m)^usage: .*(\n  .*)*\n", "usage: <usage>\n", text)
    return re.sub(r"(?m)^[^\n]*?: error: ", "<prog>: error: ", text)


def drive(module: Any, argv_for: Callable[[str, str], list[str]], name: str) -> dict[str, Any]:
    """Run scenario `name` through `module.main`. argv_for(payload_file, output_file) builds the argv."""
    gh, payload = FakeGitHub(), good_payload()
    SCENARIOS[name](gh, payload)
    return _run_main(module, gh, lambda pf, out: argv_for(pf, out), payload)


def _run_main(module: Any, gh: FakeGitHub, argv_for: Callable[[str, str], list[str]],
              payload: dict[str, Any] | None) -> dict[str, Any]:
    out, err = io.StringIO(), io.StringIO()
    with tempfile.TemporaryDirectory() as d:
        pfile, ofile = os.path.join(d, "p.json"), os.path.join(d, "out")
        if payload is not None:
            with open(pfile, "w") as f:
                json.dump(payload, f)
        original = module.GitHub
        module.GitHub = lambda repo, image_repo, uat_token=None: gh
        try:
            with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
                try:
                    code = module.main(argv_for(pfile, ofile))
                except SystemExit as e:
                    code = e.code
        finally:
            module.GitHub = original
        github_output = None
        if os.path.exists(ofile):
            with open(ofile) as f:
                github_output = f.read()
    return {"exit": code, "stdout": out.getvalue(), "stderr": _normalise_usage(err.getvalue()),
            "github_output": _normalise(github_output) if github_output is not None else None,
            "downloads": sorted(gh.downloads)}


def verify_argv(pf: str, out: str) -> list[str]:
    return ["verify", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pf, "--github-output", out]


def other_cases(module: Any) -> dict[str, dict[str, Any]]:
    """The non-verify subcommands: waiver verify and waiver-payload, recheck, argument errors."""
    cases = {}
    gh = FakeGitHub()
    cases["waiver-verify"] = _run_main(module, gh, lambda pf, out: verify_argv(pf, out) + ["--waiver"],
                                       {k: v for k, v in good_payload().items()})
    gh = FakeGitHub()
    cases["waiver-payload"] = _run_main(
        module, gh, lambda pf, out: ["waiver-payload", "--repo", REPO, "--image-repo", IMAGE_REPO,
                                      "--tag", "v0.6.0", "--sha", SHA], None)
    gh = FakeGitHub()
    cases["recheck-ok"] = _run_main(
        module, gh, lambda pf, out: ["recheck", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pf],
        good_payload())
    gh = FakeGitHub()
    gh.files["install.sh"] = b"changed"
    gh.digests["install.sh"] = "sha256:" + "e" * 64
    cases["recheck-changed-asset"] = _run_main(
        module, gh, lambda pf, out: ["recheck", "--repo", REPO, "--image-repo", IMAGE_REPO, "--payload", pf],
        good_payload())
    gh = FakeGitHub()
    key = os.environ.pop("LINEAR_API_KEY", None)
    try:
        cases["file-bug-without-key"] = _run_main(
            module, gh, lambda pf, out: ["file-bug", "--tag", "v0.6.0", "--run-url", "https://example.invalid/run/1",
                                          "--refusal-file", pf], ["refused"])
    finally:
        if key is not None:
            os.environ["LINEAR_API_KEY"] = key
    gh = FakeGitHub()
    env = os.environ.pop("GITHUB_REPOSITORY", None)
    try:
        cases["missing-repo"] = _run_main(
            module, gh, lambda pf, out: ["recheck", "--image-repo", IMAGE_REPO, "--payload", pf], good_payload())
    finally:
        if env is not None:
            os.environ["GITHUB_REPOSITORY"] = env
    return cases
