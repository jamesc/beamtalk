# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci` command line: one subcommand per module that has `add_arguments` and `run`."""

import argparse
from types import ModuleType
from typing import Sequence

from . import cache_keys, ci_ok, ci_table, code_filter, core, promote_verify, workflow_paths

SUBCOMMANDS: dict[str, tuple[ModuleType, str]] = {
    "cache-keys": (cache_keys, "every cache restore-keys entry is a prefix of its key"),
    "ci-ok": (ci_ok, "ci.yml's ci-ok verdict (from $NEEDS) and structural check"),
    "ci-table": (ci_table, "the one table of what CI runs: shards, path gates, check against ci.yml"),
    "code-filter": (code_filter, "print true when a changed path (stdin) is code for ci.yml"),
    "promote-verify": (promote_verify, "verify a release candidate before promote.yml promotes it"),
    "workflow-paths": (workflow_paths, "every workflow path gate names something in the repo"),
}


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="bt-ci", description="CI gating logic (BT-6054)")
    sub = parser.add_subparsers(dest="command", required=True, metavar="subcommand")
    for name, (module, summary) in SUBCOMMANDS.items():
        module.add_arguments(sub.add_parser(name, help=summary, description=(module.__doc__ or summary).splitlines()[0]))
    return parser


def main(argv: Sequence[str]) -> int:
    args = build_parser().parse_args(argv)
    code: int = SUBCOMMANDS[args.command][0].run(args)
    return code


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main(list(__import__("sys").argv[1:])))
