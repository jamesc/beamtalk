# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`bt-ci code-filter`: print `true` when any changed path (stdin) is one ci.yml treats as code (BT-5086).

ci.yml runs on every pull_request so that its `ci-ok` aggregate check always
exists; its `changes` job calls this to decide whether the code jobs run. The
answer must equal what the old workflow-level `pull_request: paths:` filter
decided (a PR that filter would not have started is "docs-only"). The one
literal list is ci.yml's `on.push.paths` (GitHub needs it as literal YAML there),
and this reads it rather than keeping a second copy; tests/test_code_filter.py pins
it to the former pull_request list.

Usage: git diff --name-only BASE HEAD | bt-ci code-filter [ci.yml]
"""

import argparse
import sys
from pathlib import Path
from typing import Iterable, Sequence

from . import core
from .path_filter import included


def code_patterns(workflow: Path | str) -> list[str]:
    paths: list[str] = core.on_block(core.load_workflow(Path(workflow)))["push"]["paths"]
    return paths


def has_code(patterns: Sequence[str], paths: Iterable[str]) -> bool:
    return any(included(patterns, p) for p in paths if p)


def add_arguments(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("workflow", nargs="?", help="workflow to read the code list from (default: ci.yml)")


def run(args: argparse.Namespace) -> int:
    workflow = args.workflow or str(core.REPO_ROOT / core.CI_WORKFLOW)
    paths = core.parse_changed_paths(sys.stdin)
    core.out("true" if has_code(code_patterns(workflow), paths) else "false")
    return core.EXIT_OK
