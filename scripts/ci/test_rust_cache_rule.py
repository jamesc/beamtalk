# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One Rust cache rule for every workflow and composite action (BT-6862).

The rule is written at `rust-cache-save-if` in .github/actions/setup-beamtalk.
These tests read every step that restores a Rust cache and pin that:

* the action's default saves on a push to main only;
* each `shared-key` entry has the one owner listed in `OWNERS`, and every other
  step with that key says `save-if: 'false'`;
* a step without a `shared-key` (an entry of its own, saved on a push to main)
  is listed in `OWN_ENTRY`, so a new cache is a decision, not a default;
* nothing saves from a ref other than main;
* a Linux job restores only an entry that was built on its own image (BT-6878).
"""

import unittest
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
GITHUB = ROOT / ".github"

SETUP = "./.github/actions/setup-beamtalk"
RUST_CACHE = "Swatinem/rust-cache@"
DEFAULT_SAVE_IF = "${{ github.event_name == 'push' && github.ref == 'refs/heads/main' }}"

# shared-key -> (file, job) that saves the entry.
OWNERS = {
    "linux-test": ("workflows/ci.yml", "build-rust-tests"),
    "linux-plain": ("workflows/ci.yml", "build"),
    "linux-release-check": ("workflows/ci.yml", "check-release-build"),
    "dist": ("workflows/edge.yml", "build"),
    "platform-check": ("workflows/platform-checks.yml", "platform-check"),
    "desktop-tauri": ("actions/test-desktop/action.yml", ""),
}

# (file, job) with an entry of its own, saved by the action's default.
OWN_ENTRY = {
    ("workflows/ci.yml", "lint"),
    ("workflows/full-env.yml", "test-install"),
    ("workflows/liveview-e2e.yml", "e2e"),
}

# Steps that may save on a schedule too: their entry has no, or a rare, push run.
MAIN_REF_SAVES = {
    ("workflows/platform-checks.yml", "platform-check"),
    ("actions/test-desktop/action.yml", ""),
}


def cache_steps():
    """Yield (file, job, shared_key, save_if) for every step that restores a Rust cache."""
    for path in sorted(GITHUB.glob("workflows/*.yml")) + sorted(GITHUB.glob("actions/*/action.yml")):
        doc = yaml.safe_load(path.read_text(encoding="utf-8"))
        name = path.relative_to(GITHUB).as_posix()
        jobs = doc.get("jobs") or {"": doc.get("runs", {})}
        for job, body in jobs.items():
            for step in body.get("steps", []):
                uses = step.get("uses", "")
                args = step.get("with") or {}
                if name == "actions/setup-beamtalk/action.yml":
                    continue  # the pass-through itself
                if uses == SETUP:
                    # A `from-build` expression turns the cache off where ci.yml calls it, not nightly.
                    if args.get("rust-cache") == "false":
                        continue
                    yield name, job, args.get("rust-cache-shared-key"), args.get("rust-cache-save-if")
                elif uses.startswith(RUST_CACHE):
                    # rust-cache's own default is to save from any ref.
                    yield name, job, args.get("shared-key"), args.get("save-if", "true")


def callers(path):
    """Every job, of any workflow, that calls the workflow at `path`."""
    called = "./" + path.relative_to(ROOT).as_posix()
    for other in sorted(GITHUB.glob("workflows/*.yml")):
        jobs = yaml.safe_load(other.read_text(encoding="utf-8"))["jobs"]
        yield from (body for body in jobs.values() if body.get("uses") == called)


def linux_images(body, path):
    """The `ubuntu-*` labels a job of the workflow at `path` runs on.

    A `matrix.<name>` label is looked up in its matrix, and an `inputs.<name>` one in the
    jobs that call the workflow.
    """
    label = body.get("runs-on", "")
    if "inputs." in label:
        name = label.partition("inputs.")[2].split()[0]
        found = [linux_images({**call, "runs-on": call["with"][name]}, path) for call in callers(path)]
        assert found, f"nothing calls {path}"
        return set().union(*found)
    if "${{" in label:
        name = label.partition("matrix.")[2].split()[0]
        matrix = body["strategy"]["matrix"]
        labels = [*matrix.get(name, []), *(row[name] for row in matrix.get("include", []) if name in row)]
    else:
        labels = [label]
    return {text for text in labels if text.startswith("ubuntu-")}


def key_images():
    """Yield (file, job, shared_key, images) for every job that uses a shared entry, itself or through an action."""
    action_keys = {}
    for file, job, key, _save_if in cache_steps():
        if key and file.startswith("actions/"):
            action_keys.setdefault("./.github/" + file.removesuffix("/action.yml"), set()).add(key)
    for path in sorted(GITHUB.glob("workflows/*.yml")):
        for job, body in yaml.safe_load(path.read_text(encoding="utf-8"))["jobs"].items():
            for step in body.get("steps", []):
                uses, args = step.get("uses", ""), step.get("with") or {}
                own = None
                if uses == SETUP:
                    own = args.get("rust-cache-shared-key")
                elif uses.startswith(RUST_CACHE):
                    own = args.get("shared-key")
                for key in ({own} if own else action_keys.get(uses, ())):
                    yield path.relative_to(GITHUB).as_posix(), job, key, linux_images(body, path)


class RustCacheRule(unittest.TestCase):
    def test_the_default_saves_on_a_push_to_main_only(self):
        action = yaml.safe_load((GITHUB / "actions/setup-beamtalk/action.yml").read_text(encoding="utf-8"))
        self.assertEqual(action["inputs"]["rust-cache-save-if"]["default"], DEFAULT_SAVE_IF)

    def test_each_entry_has_one_owner(self):
        saved = set()
        for file, job, key, save_if in cache_steps():
            if save_if == "false":
                continue
            where = (file, job)
            if key is None:
                self.assertIn(where, OWN_ENTRY, f"{where} saves an entry of its own: share one, or list it")
            else:
                self.assertEqual(where, OWNERS.get(key), f"{where} saves `{key}`: it needs save-if 'false'")
            saved.add(key or where)
        self.assertEqual(saved, set(OWNERS) | OWN_ENTRY, "a listed owner no longer saves")

    def test_a_linux_job_restores_an_entry_of_its_own_image(self):
        images = {}
        for file, job, key, labels in key_images():
            for label in labels:
                # rust-cache puts the processor in every key, so an ARM job never gets an x86 entry.
                arch = "arm64" if label.endswith("-arm") else "x64"
                images.setdefault((key, arch), {}).setdefault(label, []).append(f"{file} {job}")
        self.assertIn("ubuntu-latest", images["linux-test", "x64"])
        self.assertIn("ubuntu-24.04", images["dist", "x64"])
        for key, by_label in images.items():
            self.assertEqual(len(by_label), 1, f"{key} is used on more than one Linux image: {by_label}")

    def test_nothing_saves_from_another_ref(self):
        for file, job, _key, save_if in cache_steps():
            if save_if in (None, "false"):
                continue
            self.assertIn((file, job), MAIN_REF_SAVES, f"{file} {job}: save-if {save_if!r}")
            self.assertIn("github.ref == 'refs/heads/main'", save_if)


if __name__ == "__main__":
    unittest.main()
