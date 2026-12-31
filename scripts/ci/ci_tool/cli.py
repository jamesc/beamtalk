# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci` command line: one subcommand per module that has `add_arguments` and `run`."""

import argparse
import io
import sys
from types import ModuleType
from typing import Sequence

from . import (cache_keys, ci_budget, ci_ok, ci_recipes, ci_table, code_filter, core, dependabot, hold_workflow_files,
               issues, nextest_partition, otp_window_green, promote_verify, prune_dev_images, prune_nightly_images,
               rolling_not_older, tag_can_move, triage, version_ahead, workflow_paths)

SUBCOMMANDS: dict[str, tuple[ModuleType, str]] = {
    "cache-keys": (cache_keys, "every cache restore-keys entry is a prefix of its key"),
    "ci-budget": (ci_budget, "report PR wall-clock and runner-minutes against the ADR 0159 target"),
    "ci-ok": (ci_ok, "ci.yml's ci-ok verdict (from $NEEDS) and structural check"),
    "ci-recipes": (ci_recipes, "just ci runs what ci.yml runs (ci-recipes.toml)"),
    "ci-table": (ci_table, "the one table of what CI runs: shards, path gates, check against ci.yml"),
    "code-filter": (code_filter, "print true when a changed path (stdin) is code for ci.yml"),
    "dependabot": (dependabot, "every composite action directory is listed in dependabot.yml"),
    "hold-workflow-files": (hold_workflow_files, "keep a rolling build's workflow files on a branch until its tag moved"),
    "issues": (issues, "where our issues are, their labels, and who may start work on one"),
    "nextest-partition": (nextest_partition, "nextest shards cover every test exactly once"),
    "otp-window-green": (otp_window_green, "has a commit passed the BEAM suites on every OTP in the window"),
    "promote-verify": (promote_verify, "verify a release candidate before promote.yml promotes it"),
    "prune-dev-images": (prune_dev_images, "delete the images of the tools older than three months from ghcr"),
    "prune-nightly-images": (prune_nightly_images, "delete the oldest nightly IDE images from ghcr"),
    "rolling-not-older": (rolling_not_older, "a rolling release is not replaced by an older build"),
    "tag-can-move": (tag_can_move, "GitHub will let a rolling release's tag move to the commit"),
    "triage": (triage, "what the triage of CI and fuzzing needs when our issues are on GitHub"),
    "version-ahead": (version_ahead, "main's VERSION is ahead of every published release"),
    "workflow-paths": (workflow_paths, "every workflow path gate names something in the repo"),
}


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="bt-ci", description="CI gating logic (BT-6054)")
    sub = parser.add_subparsers(dest="command", required=True, metavar="subcommand")
    for name, (module, summary) in SUBCOMMANDS.items():
        module.add_arguments(sub.add_parser(name, help=summary, description=(module.__doc__ or summary).splitlines()[0]))
    return parser


def main(argv: Sequence[str]) -> int:
    for stream in (sys.stdout, sys.stderr):
        if isinstance(stream, io.TextIOWrapper):  # on Windows a redirected one can't write every character
            stream.reconfigure(encoding="utf-8")
    args = build_parser().parse_args(argv)
    code: int = SUBCOMMANDS[args.command][0].run(args)
    return code


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main(list(sys.argv[1:])))
