# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Delete versions of a container package on ghcr: shared by the `prune-*-images` subcommands."""

import json
import sys
from typing import Any, Callable, Mapping, Sequence

from . import core
from .core import GhError, GhRunner, gh_api

Version = Mapping[str, Any]


def delete_versions(run: GhRunner, owner: str, package: str, choose: Callable[[Sequence[Version]], Sequence[Version]],
                    what: str, rule: str) -> int:
    """Delete the versions that `choose` picks; each is {id, created_at, tags}. `what` and `rule` are for the messages.

    Needs `gh` authenticated (GH_TOKEN) with `packages: write`.
    """
    try:
        kind = gh_api(run, f"users/{owner}", ".type")
        if kind is None:
            raise GhError(f"no user or organization {owner}")
        base = f"{'orgs' if kind == 'Organization' else 'users'}/{owner}/packages/container/{package}/versions"
        listing = gh_api(run, f"{base}?per_page=100", ".[] | {id, created_at, tags: .metadata.container.tags}", "--paginate")
        if listing is None:
            raise GhError(f"no package {package}, or no access to it")
        old = choose([json.loads(line) for line in listing.splitlines()])
    except GhError as e:
        print(f"::warning::could not delete old {what}: {e}", file=sys.stderr)
        return core.EXIT_FAIL
    failed = 0
    for version in old:
        name = f"{package}:{', '.join(version['tags']) or '(no tag)'} ({version['created_at']})"
        try:
            # A 404 means that it is gone already.
            gh_api(run, f"{base}/{version['id']}", ".", "-X", "DELETE")
            print(f"Deleted {name}.")
        except GhError as e:
            # The others still go: one that GitHub never lets go must not keep every older one.
            failed += 1
            print(f"::warning::could not delete {name}: {e}", file=sys.stderr)
    print(f"{len(old) - failed} {what} deleted; {rule}.")
    return core.EXIT_FAIL if failed else core.EXIT_OK
