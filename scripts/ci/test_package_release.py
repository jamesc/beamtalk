# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for scripts/ci/package_release.py and package-release.yml (BT-6218)."""

import contextlib
import io
import json
import os
import re
import shutil
import subprocess
import tempfile
import tomllib
import unittest
import unittest.mock
from pathlib import Path

import yaml

import package_release as pr

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "scripts/ci/fixtures/package-release"
WORKFLOW = ROOT / ".github/workflows/package-release.yml"
GIT_URL = "https://github.com/jamesc/beamtalk-agents.git"


def manifest(version, name="agents", extra=""):
    return (
        f'[package]\nname = "{name}"\nversion = "{version}"\n'
        f'description = "Agent backends"\nlicenses = ["Apache-2.0"]\n{extra}'
    )


def run_cli(*argv):
    out = io.StringIO()
    with contextlib.redirect_stdout(out):
        code = pr.main(list(argv))
    return code, out.getvalue()


CHANGELOG = """# Changelog

## Unreleased

Work in progress.

## 0.1.10

Ten.

## 0.1.1

One: first line.

```
## not a heading
```

Last line.


## 0.1.0

Zero.
"""


class ChangelogNotesTests(unittest.TestCase):
    def test_exact_heading_match_excludes_the_heading_and_stops_at_the_next(self):
        self.assertEqual(pr.changelog_section(CHANGELOG, "0.1.0"), "Zero.")

    def test_prefix_version_does_not_match_a_longer_one(self):
        self.assertEqual(pr.changelog_section(CHANGELOG, "0.1.10"), "Ten.")
        self.assertTrue(pr.changelog_section(CHANGELOG, "0.1.1").startswith("One:"))
        self.assertIsNone(pr.changelog_section("## 0.1.10\nTen.\n", "0.1.1"))

    def test_last_section_runs_to_the_end_of_the_file(self):
        self.assertEqual(pr.changelog_section("## 1.0.0\nOnly.\nTwo lines.", "1.0.0"), "Only.\nTwo lines.")

    def test_trailing_blank_lines_are_trimmed(self):
        body = pr.changelog_section(CHANGELOG, "0.1.1")
        self.assertTrue(body.endswith("Last line."))
        self.assertEqual(pr.changelog_section("## 1.0.0\n\n\nText\n\n\n", "1.0.0"), "Text")

    def test_fenced_hashes_are_not_a_heading(self):
        self.assertIn("## not a heading", pr.changelog_section(CHANGELOG, "0.1.1"))

    def test_unreleased_is_ignored(self):
        self.assertIsNone(pr.changelog_section("## Unreleased\nSoon.\n", "0.1.0"))
        self.assertEqual(pr.changelog_section("## Unreleased\nSoon.\n## 0.1.0\nDone.\n", "0.1.0"), "Done.")
        self.assertEqual(pr.changelog_section(CHANGELOG, "0.1.0"), "Zero.")

    def test_missing_or_empty_section_is_none(self):
        self.assertIsNone(pr.changelog_section(CHANGELOG, "9.9.9"))
        self.assertIsNone(pr.changelog_section("## 1.0.0\n\n## 0.9.0\nx\n", "1.0.0"))


class NotesCommandTests(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.tmp)
        self.log = self.tmp / "CHANGELOG.md"
        self.out = self.tmp / "notes.md"

    def notes(self, version, *extra):
        return run_cli("notes", "--version", version, "--changelog", str(self.log),
                       "--out", str(self.out), *extra)

    def test_section_is_written_for_notes_file(self):
        self.log.write_text(CHANGELOG)
        code, out = self.notes("0.1.0")
        self.assertEqual(code, 0)
        self.assertIn("source=changelog", out)
        self.assertEqual(self.out.read_text(), "Zero.\n")

    def test_no_section_falls_back_with_a_notice(self):
        self.log.write_text(CHANGELOG)
        code, out = self.notes("2.0.0")
        self.assertEqual(code, 0)
        self.assertIn("source=generated", out)
        self.assertIn("::notice::", out)
        self.assertFalse(self.out.exists())

    def test_missing_changelog_falls_back(self):
        code, out = self.notes("1.0.0")
        self.assertEqual(code, 0)
        self.assertIn("source=generated", out)

    def test_dry_run_prints_the_notes(self):
        self.log.write_text(CHANGELOG)
        _, out = self.notes("0.1.0", "--dry-run")
        self.assertIn("DRY RUN", out)
        self.assertIn("Zero.", out)


class Scratch(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._tmp.cleanup)
        self.tmp = Path(self._tmp.name)
        env = {k: v for k, v in os.environ.items() if k != "GITHUB_OUTPUT"}
        patcher = unittest.mock.patch.dict(os.environ, env, clear=True)
        patcher.start()
        self.addCleanup(patcher.stop)

    def registry(self):
        dest = self.tmp / "registry"
        shutil.copytree(FIXTURES / "registry", dest)
        return dest

    def write_manifest(self, version, **kw):
        path = self.tmp / "beamtalk.toml"
        path.write_text(manifest(version, **kw))
        return path


class RegistryEntryFixture(unittest.TestCase):
    """The writer matches `beamtalk publish` byte for byte (see publish.rs)."""

    def test_cases_match_expected(self):
        cases = json.loads((FIXTURES / "registry-entry-cases.json").read_text())["cases"]
        self.assertTrue(cases)
        for case in cases:
            optional = {key: case.get(key.replace("-", "_")) for key in pr.OPTIONAL_KEYS}
            with self.subTest(case["name"]):
                if case["existing"] is not None:
                    got = pr.append_version_block(
                        case["existing"], case["version"], case["git"], case["tag"],
                        optional,
                    )
                else:
                    got = pr.render_new_entry(
                        case["package"], case.get("description"), case.get("licenses", []),
                        case["version"], case["git"], case["tag"], optional,
                    )
                self.assertEqual(got, case["expected"])

    def test_fixture_registry_file_is_a_real_registry_entry(self):
        text = (FIXTURES / "registry/packages/agents.toml").read_text()
        self.assertTrue(pr.version_listed(text, "0.1.2"))
        self.assertFalse(pr.version_listed(text, "0.1.3"))


class WebAddressFixture(unittest.TestCase):
    """The same addresses are refused as in a manifest (see web_address.rs)."""

    def setUp(self):
        self.cases = tomllib.loads((FIXTURES / "web-address-cases.toml").read_text())

    def test_accepted(self):
        self.assertTrue(self.cases["accepted"])
        for address in self.cases["accepted"]:
            with self.subTest(address):
                self.assertIsNone(pr.web_address_problem(address))

    def test_refused_with_the_reason_and_without_the_address(self):
        self.assertEqual(len(self.cases["refused"]), 4)
        for reason, addresses in self.cases["refused"].items():
            for address in addresses:
                with self.subTest(address):
                    with self.assertRaises(pr.ReleaseError) as caught:
                        pr.check_web_addresses({"documentation": address})
                    self.assertIn(reason, str(caught.exception))
                    self.assertIn("[package] documentation", str(caught.exception))
                    self.assertNotIn("s3cret", str(caught.exception))

    def test_only_a_string_is_an_address(self):
        self.assertEqual(pr.web_address_problem(["https://x.test"]), "it is not a string")


class RegistryCommand(Scratch):
    def run_registry(self, version, *extra, name="agents"):
        reg = self.registry()
        man = self.write_manifest(version, name=name)
        code, out = run_cli(
            "registry", "--manifest", str(man), "--repository", "jamesc/beamtalk-agents",
            "--registry-dir", str(reg), *extra,
        )
        return code, out, reg

    def test_new_version_is_appended(self):
        code, out, reg = self.run_registry("0.1.3")
        self.assertEqual(code, 0)
        self.assertIn("changed=true", out)
        text = (reg / "packages/agents.toml").read_text()
        original = (FIXTURES / "registry/packages/agents.toml").read_text()
        self.assertTrue(text.startswith(original.rstrip()))
        self.assertTrue(text.endswith(
            f'\n\n[[versions]]\nversion = "0.1.3"\ngit = "{GIT_URL}"\ntag = "v0.1.3"\n'
        ))

    def test_already_listed_changes_nothing_and_opens_no_pr(self):
        code, out, reg = self.run_registry("0.1.2")
        self.assertEqual(code, 0)
        self.assertIn("changed=false", out)
        self.assertIn("no registry PR", out)
        self.assertEqual(
            (reg / "packages/agents.toml").read_text(),
            (FIXTURES / "registry/packages/agents.toml").read_text(),
        )

    def test_dry_run_prints_the_diff_and_writes_nothing(self):
        code, out, reg = self.run_registry("0.1.3", "--dry-run")
        self.assertEqual(code, 0)
        self.assertIn("DRY RUN", out)
        self.assertIn('+version = "0.1.3"', out)
        self.assertIn("--- a/packages/agents.toml", out)
        self.assertEqual(
            (reg / "packages/agents.toml").read_text(),
            (FIXTURES / "registry/packages/agents.toml").read_text(),
        )

    def test_first_release_creates_the_file(self):
        code, out, reg = self.run_registry("0.1.0", name="newpkg")
        self.assertEqual(code, 0)
        text = (reg / "packages/newpkg.toml").read_text()
        self.assertTrue(text.startswith(
            'name = "newpkg"\ndescription = "Agent backends"\nlicenses = ["Apache-2.0"]\n\n'
        ))
        self.assertTrue(pr.version_listed(text, "0.1.0"))

    def test_package_name_cannot_escape_the_packages_directory(self):
        code, out, _ = self.run_registry("0.1.0", name="../evil")
        self.assertEqual(code, 1)
        self.assertIn("::error::", out)

    def test_min_beamtalk_is_carried_over(self):
        reg = self.registry()
        man = self.tmp / "beamtalk.toml"
        man.write_text(manifest("0.2.0", extra='min-beamtalk = "0.7.0"\n'))
        code, _ = run_cli(
            "registry", "--manifest", str(man), "--repository", "jamesc/beamtalk-agents",
            "--registry-dir", str(reg),
        )
        self.assertEqual(code, 0)
        self.assertIn('min-beamtalk = "0.7.0"\n', (reg / "packages/agents.toml").read_text())


    def test_a_bad_address_is_not_written(self):
        reg = self.registry()
        for version, name in (("0.2.0", "agents"), ("0.1.0", "newpkg")):
            with self.subTest(name):
                man = self.write_manifest(
                    version, name=name, extra='repository = "https://me:s3cret@x.test/"\n'
                )
                code, out = run_cli(
                    "registry", "--manifest", str(man), "--repository", "jamesc/beamtalk-agents",
                    "--registry-dir", str(reg),
                )
                self.assertEqual(code, 1)
                self.assertNotIn("s3cret", out)
        self.assertFalse((reg / "packages/newpkg.toml").exists())
        self.assertEqual(
            (reg / "packages/agents.toml").read_text(),
            (FIXTURES / "registry/packages/agents.toml").read_text(),
        )


class CheckCommand(Scratch):
    def test_a_bad_address_is_refused_before_the_tag(self):
        man = self.write_manifest(
            "0.1.3", extra='repository = "git@github.com:jamesc/x.git"\n'
        )
        code, out = run_cli("check", "--manifest", str(man))
        self.assertEqual(code, 1)
        self.assertIn("::error::beamtalk.toml [package] repository", out)
        self.assertNotIn("tag=", out)

    def test_free_tag_passes_and_reports_outputs(self):
        man = self.write_manifest("0.1.3")
        code, out = run_cli("check", "--manifest", str(man))
        self.assertEqual(code, 0)
        for line in ("name=agents", "version=0.1.3", "tag=v0.1.3"):
            self.assertIn(line, out)

    def test_existing_tag_is_refused(self):
        man = self.write_manifest("0.1.3")
        code, out = run_cli("check", "--manifest", str(man), "--tag-exists")
        self.assertEqual(code, 1)
        self.assertIn("v0.1.3 already exists", out)
        self.assertNotIn("tag=", out)

    def test_tag_lookup_through_the_api(self):
        man = self.write_manifest("0.1.3")
        for returncode, stderr, expected in (
            (0, "", 1), (1, "gh: Not Found (HTTP 404)", 0), (1, "gh: HTTP 500", 1),
        ):
            with self.subTest(returncode=returncode, stderr=stderr):
                # An existing tag answers with the SHA it points at.
                done = subprocess.CompletedProcess([], returncode, "a" * 40 + "\n" if returncode == 0 else "", stderr)
                with unittest.mock.patch("subprocess.run", return_value=done) as run:
                    code, out = run_cli("check", "--manifest", str(man), "--repository", "jamesc/beamtalk-agents")
                self.assertEqual(code, expected)
                self.assertIn("repos/jamesc/beamtalk-agents/git/ref/tags/v0.1.3", run.call_args.args[0])

    def test_malformed_versions_are_refused(self):
        for bad in ("1.0", "1.0.0-rc1", "v1.0.0", "1.0.0+build", "01a.0.0", ""):
            with self.subTest(bad):
                man = self.write_manifest(bad)
                code, out = run_cli("check", "--manifest", str(man))
                self.assertEqual(code, 1)
                self.assertIn("X.Y.Z", out)

    def check_with_tag_at(self, tag_sha, *flags):
        man = self.write_manifest("0.1.3")
        done = subprocess.CompletedProcess([], 0, tag_sha + "\n", "")
        with unittest.mock.patch("subprocess.run", return_value=done):
            return run_cli(
                "check", "--manifest", str(man), "--repository", "jamesc/beamtalk-agents", *flags
            )

    def test_existing_tag_is_refused_even_at_the_same_sha_by_default(self):
        code, out = self.check_with_tag_at("a" * 40, "--head-sha", "a" * 40)
        self.assertEqual(code, 1)
        self.assertIn("already exists", out)
        self.assertIn("resume", out)

    def test_resume_accepts_a_tag_already_on_the_released_commit(self):
        code, out = self.check_with_tag_at("a" * 40, "--resume", "--head-sha", "a" * 40)
        self.assertEqual(code, 0)
        self.assertIn("tag_exists=true", out)
        self.assertIn("resuming at the registry step", out)

    def test_resume_still_refuses_a_tag_on_another_commit(self):
        code, out = self.check_with_tag_at("b" * 40, "--resume", "--head-sha", "a" * 40)
        self.assertEqual(code, 1)
        self.assertNotIn("tag_exists=true", out)

    def test_a_free_tag_reports_tag_exists_false(self):
        man = self.write_manifest("0.1.3")
        _, out = run_cli("check", "--manifest", str(man))
        self.assertIn("tag_exists=false", out)

    def test_trailing_newline_does_not_pass_validation(self):
        with self.assertRaises(pr.ReleaseError):
            pr.exact_version({"version": "1.0.0\n"})
        with self.assertRaises(pr.ReleaseError):
            pr.package_name({"name": "agents\n"})

    def test_missing_version_is_refused(self):
        man = self.tmp / "beamtalk.toml"
        man.write_text('[package]\nname = "agents"\n')
        code, _ = run_cli("check", "--manifest", str(man))
        self.assertEqual(code, 1)

    def test_dry_run_shows_the_tag_step(self):
        man = self.write_manifest("0.1.3")
        code, out = run_cli("check", "--manifest", str(man), "--dry-run")
        self.assertEqual(code, 0)
        self.assertIn("DRY RUN: would create tag v0.1.3", out)

    def test_outputs_go_to_github_output(self):
        man = self.write_manifest("0.1.3")
        gh_out = self.tmp / "out"
        os.environ["GITHUB_OUTPUT"] = str(gh_out)
        run_cli("check", "--manifest", str(man))
        self.assertEqual(
            gh_out.read_text().splitlines(),
            ["name=agents", "version=0.1.3", "tag=v0.1.3", "tag_exists=false"],
        )


class WarningsCommand(Scratch):
    def publish(self, script):
        """Run `warnings` with a `beamtalk` that is the shell script `script`."""
        program = self.tmp / "beamtalk"
        program.write_text(f"#!/bin/sh\n{script}\n")
        program.chmod(0o755)
        code, out = run_cli("warnings", "--beamtalk", str(program))
        self.assertEqual(code, 0)
        return out

    def test_each_warning_is_an_annotation(self):
        out = self.publish(
            '[ "$*" = "publish --dry-run" ] || exit 9\n'
            "git config user.name >/dev/null && git config user.email >/dev/null || exit 8\n"
            "echo 'warning: 100% sure' >&2; echo other >&2; echo 'warning: two' >&2\n"
            "echo 'Would create tag: v0.1.1'"
        )
        self.assertEqual(
            out,
            "::warning title=beamtalk publish::100%25 sure\n"
            "::warning title=beamtalk publish::two\n",
        )

    def test_no_warnings(self):
        self.assertNotIn("::", self.publish("echo 'Would create tag: v0.1.1'"))

    def test_a_failure_is_shown_and_does_not_stop_the_release(self):
        out = self.publish("echo first >&2; echo second >&2; exit 1")
        self.assertIn("did not run: first%0Asecond\n", out)
        code, out = run_cli("warnings", "--beamtalk", str(self.tmp / "missing"))
        self.assertEqual(code, 0)
        self.assertIn("::warning title=beamtalk publish::The checks", out)


class DetectCommand(Scratch):
    def git(self, *args):
        subprocess.run(
            ["git", "-c", "user.name=t", "-c", "user.email=t@example.test", *args],
            cwd=self.tmp, check=True, capture_output=True,
        )

    def head(self):
        return subprocess.run(
            ["git", "rev-parse", "HEAD"], cwd=self.tmp, check=True, capture_output=True, text=True
        ).stdout.strip()

    def commit(self, text, message):
        (self.tmp / "beamtalk.toml").write_text(text)
        self.git("add", "-A")
        self.git("commit", "-q", "-m", message)

    def detect(self, before):
        cwd = os.getcwd()
        os.chdir(self.tmp)
        try:
            return run_cli("detect", "--before", before)
        finally:
            os.chdir(cwd)

    def setUp(self):
        super().setUp()
        self.git("init", "-q", "-b", "main")
        self.commit(manifest("0.1.2"), "initial")
        self.first = self.head()

    def test_version_bump_is_detected(self):
        self.commit(manifest("0.1.3"), "release")
        code, out = self.detect(self.first)
        self.assertEqual(code, 0)
        self.assertIn("changed=true", out)

    def test_other_manifest_edit_is_not_a_release(self):
        self.commit(manifest("0.1.2", extra='\n[dependencies]\n'), "deps")
        code, out = self.detect(self.first)
        self.assertEqual(code, 0)
        self.assertIn("changed=false", out)

    def test_new_branch_push_falls_back_to_the_parent_commit(self):
        self.commit(manifest("0.1.3"), "release")
        _, out = self.detect(pr.ZERO_SHA)
        self.assertIn("changed=true", out)

    def test_unknown_before_sha_falls_back_to_the_parent_commit(self):
        self.commit(manifest("0.1.2", extra="\n"), "whitespace")
        _, out = self.detect("1" * 40)
        self.assertIn("changed=false", out)

    def test_first_commit_counts_as_a_release(self):
        _, out = self.detect(pr.ZERO_SHA)
        self.assertIn("changed=true", out)


class WorkflowShape(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = WORKFLOW.read_text()
        cls.wf = yaml.safe_load(cls.text)
        # PyYAML reads the bare key `on` as True.
        cls.on = cls.wf.get("on", cls.wf.get(True))

    def test_is_a_reusable_workflow_only(self):
        self.assertEqual(list(self.on), ["workflow_call"])
        call = self.on["workflow_call"]
        self.assertFalse(call["secrets"]["REGISTRY_TOKEN"]["required"])
        self.assertIn("ref", call["inputs"])
        self.assertIn("dry-run", call["inputs"])
        self.assertFalse(call["inputs"]["resume"]["default"])
        self.assertIn("tooling-ref", call["inputs"])

    def test_third_party_actions_are_pinned_to_shas(self):
        uses = re.findall(r"^\s*(?:- )?uses:\s*(\S+)", self.text, re.M)
        self.assertTrue(uses)
        for ref in uses:
            with self.subTest(ref):
                self.assertRegex(ref, r"@[0-9a-f]{40}$")

    def test_never_pushes_to_a_protected_branch(self):
        # Pushes are only to the registry's release/ branch, from a token that
        # reaches the registry alone; no command pushes the package repo.
        pushes = re.findall(r"git [^\n]*\bpush\b[^\n]*", self.text)
        self.assertTrue(pushes)
        for line in pushes:
            self.assertIn("release/", line, line)
        self.assertNotRegex(self.text, r"git push[^\n]*\bmain\b")
        self.assertEqual(self.wf["permissions"], {"contents": "read"})
        job = self.wf["jobs"]["release"]
        self.assertEqual(job["permissions"], {"contents": "write"})

    def test_missing_secret_skips_only_the_registry_pr(self):
        steps = self.wf["jobs"]["release"]["steps"]
        names = [s.get("name", "") for s in steps]
        tag_at = next(i for i, n in enumerate(names) if "tag" in n.lower() and "release" in n.lower())
        registry = [s for s in steps[tag_at + 1:] if "registry" in s.get("name", "").lower()]
        self.assertTrue(registry)
        self.assertIn("REGISTRY_TOKEN", self.text)
        self.assertIn("::notice::", self.text)
        for step in registry:
            if step.get("id") == "registry_access" or "Skip" in step.get("name", ""):
                continue
            # Gated on the token directly, or on the output of a step that is.
            cond = step.get("if", "")
            self.assertTrue(
                "has_token" in cond or "steps.registry.outputs" in cond, step["name"]
            )

    def test_the_warnings_come_first_and_never_hold_a_release_back(self):
        warnings, release = (self.wf["jobs"][name] for name in ("warnings", "release"))
        self.assertEqual(release["needs"], "warnings")
        self.assertEqual(release["if"], "${{ !cancelled() }}")
        self.assertTrue(warnings["continue-on-error"])
        # The installed toolchain gets no token that can write.
        self.assertEqual(warnings["permissions"], {"contents": "read"})
        self.assertNotIn("secrets.", str(warnings))
        self.assertNotIn("github.token", str(warnings))
        self.assertNotIn("install.sh", str(release))
        # Compared with the index that the release goes to.
        show = warnings["steps"][-1]
        self.assertEqual(show["env"]["REGISTRY"], "${{ inputs.registry-repository }}")
        self.assertIn('BEAMTALK_REGISTRY="https://github.com/$REGISTRY.git"', show["run"])

    def test_token_is_not_written_into_git_config(self):
        self.assertNotRegex(self.text, r"x-access-token:\$\{\{")
        self.assertIn("::add-mask::", self.text)


if __name__ == "__main__":
    unittest.main()
