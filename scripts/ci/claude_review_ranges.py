#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Compute the two diffs claude-review.yml hands to the reviewer (BT-6861).

* The full diff: the PR against its merge base with the base branch as it is now. The
  event's base SHA is only a fallback, because it can be older than a merged-in main,
  and then the diff would hold main's changes too.
* The incremental diff: what the PR's author changed since the last completed review.
  The PR's own diff as it was reviewed is replayed onto the new merge base
  (`git merge-tree`), and the result is compared with the new head. What the base branch
  brought in is on both sides, so it drops out. A conflict resolution stays in: the
  replayed side has the conflict markers, the head has the resolution. A conflict whose
  resolution shows no difference (a file kept that main deleted, one side of a binary)
  makes the increment the full PR. A rebase or any other force-push works the same way.

The last completed review is found through the marker claude-review.yml writes as the last
line of each review with a verdict. A review's `commit_id` does not say it: GitHub moves
it to the new head when a merge leaves the PR's diff unchanged. The event's `before` does
not either: the review of that push may have been cancelled by this one.

Whenever the last reviewed state is not known, the increment is the full PR. A failing
git command fails the step, and so the gate: never review an empty diff by mistake.
Uses only the standard library, so that a package repository can copy it.

The workflow runs the copy on `main`, never the PR's: later steps of that job hold secrets.
A change here therefore takes effect once it is merged.
"""

import argparse
import json
import re
import subprocess
import sys
from pathlib import Path

REVIEWER = "github-actions[bot]"
# Last line of the review body, so text the reviewer wrote above it cannot pose as it.
MARKER_RE = re.compile(r"(?:^|\n)<!-- claude-review-head: ([0-9a-f]{40}) -->\s*\Z")

# Left out of the diffs: noise the prompt's DO-NOT-FLAG list also names. The other
# *.app.src files are hand-maintained configuration and are kept.
EXCLUDES = [
    ".",
    ":(exclude,glob)**/*.lock",
    ":(exclude,glob)**/*.core",
    ":(exclude,glob)**/beamtalk_stdlib.app.src",
    ":(exclude,glob)**/fixtures/**",
    ":(exclude,glob)**/test_fixtures/**",
]


def git(*args, ok=(0,)):
    """Run git and return the finished process; an exit code not in `ok` raises."""
    done = subprocess.run(["git", *args], capture_output=True, check=False)
    if done.returncode not in ok:
        raise RuntimeError(
            f"git {' '.join(args)} exited {done.returncode}: "
            f"{done.stderr.decode(errors='replace').strip()}")
    return done


def rev(*args):
    return git(*args).stdout.decode().strip()


def has_commit(sha):
    return git("cat-file", "-e", f"{sha}^{{commit}}", ok=(0, 1, 128)).returncode == 0


def last_reviewed(lines, head):
    """The head SHA of the newest completed review that is not of `head` itself.

    `lines` holds one JSON object ({"user", "body"}) per review, oldest first. A re-run
    on the same head must not count its own earlier review: it would find nothing new.
    """
    found = None
    for line in lines:
        if not line.strip():
            continue
        review = json.loads(line)
        marker = MARKER_RE.search(review.get("body") or "")
        if review.get("user") == REVIEWER and marker and marker[1] != head:
            found = marker[1]
    return found


def merge_base(base_ref, base_sha, head):
    """Merge base of `head` with the base branch's tip, or with the event's base SHA."""
    tip = f"refs/remotes/origin/{base_ref}"
    if not has_commit(tip):
        tip = base_sha
    return rev("merge-base", tip, head)


def replay(old_base, old_head, new_base):
    """Tree of the diff `old_base..old_head` applied to `new_base`, conflicts marked.

    Returns the tree and the conflicted paths, or None for the paths without a conflict.
    """
    # Exit code 1 means conflicts: the tree is still written, with the markers in it.
    done = git("merge-tree", "--write-tree", "--no-messages", "--name-only", "-z",
               f"--merge-base={old_base}", new_base, old_head, ok=(0, 1))
    tree, *paths = done.stdout.rstrip(b"\0").split(b"\0")
    return tree.decode(), set(paths) if done.returncode == 1 else None


def compute(base_ref, base_sha, head, reviewed):
    """Return the two `git diff` argument lists and the note for the reviewer."""
    base = merge_base(base_ref, base_sha, head)
    full = [f"{base}...{head}"]
    if reviewed is None:
        return full, full, (
            "No earlier completed review of this PR is on record, so the incremental diff "
            "IS the full diff.")
    if not has_commit(reviewed):
        # A force-push leaves the old head on no branch; GitHub still serves it by SHA.
        git("fetch", "--quiet", "--no-tags", "origin", reviewed, ok=range(256))
    if not has_commit(reviewed):
        return full, full, (
            f"The last reviewed commit ({reviewed}) is gone after a force-push, so the "
            "incremental diff IS the full diff.")

    old_base = merge_base(base_ref, base_sha, reviewed)
    tree, conflicted = replay(old_base, reviewed, base)
    incr = [tree, head]
    # --no-renames: a renamed file must be listed under both of its names.
    changed = set(filter(None, git("diff", "--name-only", "--no-renames", "-z", *incr)
                         .stdout.split(b"\0")))
    if conflicted is not None and (not conflicted or conflicted - changed):
        # Not every conflict leaves markers: for modify/delete, binaries and renames the
        # tree holds one side, and a resolution that keeps that side shows no difference.
        return full, full, (
            f"The last completed review was of {reviewed}. This PR's earlier diff conflicts "
            f"with its new base ({old_base}..{base}), and the resolution of at least one "
            "conflict can't be shown as a change (for example a file that the base branch "
            "deleted and this PR keeps), so the incremental diff IS the full diff. Check "
            "that each file still fits what the base branch did to it.")
    reviewable = git("diff", "--quiet", *incr, "--", *EXCLUDES, ok=(0, 1)).returncode == 1

    note = [f"The last completed review was of {reviewed}."]
    if not changed:
        note.append("Since then NOTHING changed in this PR's own diff, so the incremental "
                    "diff is empty.")
    elif not reviewable:
        note.append("Since then this PR's own diff changed only in the excluded files, so "
                    "the incremental diff is empty.")
    else:
        note.append("The incremental diff holds what this PR's author changed since then.")
    if conflicted is not None:
        note.append("This PR's earlier diff conflicts with its new base: the removed lines "
                    "with conflict markers (<<<<<<<, =======, >>>>>>>) are not in any "
                    "commit, they show what the author resolved. Check each resolution.")
    if old_base != base:
        note.append(
            f"The base branch also moved under this PR ({old_base}..{base}). Those changes "
            "are NOT part of this PR and are left out of both diffs. Check whether they "
            "affect it (something it calls, tests or documents was changed, moved or "
            f"removed): list them with `git diff --stat {old_base}..{base}` and read only "
            "the files that matter to this PR. Report a problem only where it is one of "
            "this PR.")
    note.append("Give your verdict on the full PR either way.")
    return full, incr, " ".join(note)


def write_diff(path, diff_range):
    path.write_bytes(git("diff", "-U20", *diff_range, "--", *EXCLUDES).stdout)


def main(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split("\n", 1)[0])
    ap.add_argument("--base-ref", required=True, help="name of the PR's base branch")
    ap.add_argument("--base-sha", required=True, help="base SHA of the event")
    ap.add_argument("--head", required=True, help="head SHA of the PR")
    ap.add_argument("--reviews", required=True, type=Path,
                    help="the PR's reviews, one JSON object per line, oldest first")
    ap.add_argument("--out", required=True, type=Path, help="directory for the diffs")
    ap.add_argument("--note", required=True, type=Path, help="file for the reviewer's note")
    ap.add_argument("--github-output", required=True, type=Path)
    args = ap.parse_args(argv)

    # Not splitlines(): it also splits on characters JSON leaves raw in a string (U+0085).
    listed = args.reviews.read_text(encoding="utf-8").split("\n")
    reviewed = last_reviewed(listed, args.head)
    full, incr, note = compute(args.base_ref, args.base_sha, args.head, reviewed)
    write_diff(args.out / ".claude-review-full.diff", full)
    write_diff(args.out / ".claude-review-incr.diff", incr)
    args.note.write_text(note + "\n")
    with args.github_output.open("a") as out:
        out.write(f"full={' '.join(full)}\nincr={' '.join(incr)}\n")
    print(note)
    return 0


if __name__ == "__main__":
    sys.exit(main())
