# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""platform-checks.yml's (ci-platforms.yml and nightly.yml call it) macOS and Windows platform-check shards run every test once (BT-5771, BT-6846).

Each leg runs `just test-rust-platform` as nextest `count:i/N` partitions
across N jobs. These tests pin that:

* each OS's matrix entries are shards 1..N of one N (N >= 2, the table's
  `platform-checks` entry);
* a shard runs its partition, and the last shard lints;
* shard 1 runs the partition check with the same N, and only one shard saves
  the Rust cache the shards share;
* ci.yml's Linux `test-rust` job (BT-6076) is a matrix of shards 1..N, N being
  the `test-rust` row of scripts/ci/ci-table.toml (which the Justfile's
  `linux_rust_shards` reads too), each running `just test-rust-shard`,
  with the partition proof in exactly one shard, and the hermetic-home check
  once, in test-integration-b;
* `bt-ci nextest-partition` (scripts/ci/ci_tool/nextest_partition.py) rejects a gap, an overlap or a stray
  test, and scripts/ci/nextest_slowest.py reads a nextest JUnit report;
* nightly.yml's Windows legs together run every suite once, and `publish-nightly`
  waits for all of them.
"""

import json
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

import yaml

from ci_tool import nextest_partition as cnp
import nextest_slowest as slowest
from ci_tool import ci_table

ROOT = Path(__file__).resolve().parents[2]
PLATFORMS_YML = ROOT / ".github/workflows/platform-checks.yml"
CI_YML = ROOT / ".github/workflows/ci.yml"
NIGHTLY_YML = ROOT / ".github/workflows/nightly.yml"
JUSTFILE = ROOT / "Justfile"


def job():
    return yaml.safe_load(PLATFORMS_YML.read_text())["jobs"]["platform-check"]


def step(name):
    steps = [s for s in job()["steps"] if s.get("name") == name or s.get("name", "").startswith(name + " (BT-")]
    assert len(steps) == 1, f"one step named {name!r}, found {len(steps)}"
    return steps[0]


class Matrix(unittest.TestCase):
    def test_each_oss_shards_are_one_to_n(self):
        include = job()["strategy"]["matrix"]["include"]
        n = ci_table.load()["other"]["platform-checks"]["shards"]
        self.assertGreaterEqual(n, 2)
        self.assertEqual({e["os"] for e in include}, {"macos-latest", "windows-2022"})
        for os_name in {e["os"] for e in include}:
            shards = [e for e in include if e["os"] == os_name]
            self.assertEqual(sorted(e["shard"] for e in shards), list(range(1, n + 1)), os_name)
            self.assertEqual({e["shards"] for e in shards}, {n}, os_name)

    def test_job_name_tells_shards_apart(self):
        self.assertIn("matrix.shard", job()["name"])


class Steps(unittest.TestCase):
    def test_a_shard_runs_its_partition_and_the_last_lints(self):
        s = step("Build, lint, and fast tests")
        self.assertNotIn("if", s)
        self.assertEqual(s["env"]["SHARD"], "${{ matrix.shard }}")
        self.assertEqual(s["env"]["SHARDS"], "${{ matrix.shards }}")
        self.assertIn('just test-rust-platform-shard "count:$SHARD/$SHARDS"', s["run"])
        self.assertIn('if [ "$SHARD" = "$SHARDS" ]; then\n  just platform-lint', s["run"])

    def test_shard_one_checks_the_partition(self):
        s = step("Shards cover every test once")
        self.assertEqual(s["if"], "matrix.shard == 1")
        self.assertEqual(s["run"].strip(), "just check-rust-platform-partition ${{ matrix.shards }}")

    def test_one_shard_saves_the_shared_rust_cache(self):
        # The cache is the setup-beamtalk action's (BT-6339): the input is rust-cache's `save-if`.
        s = step("Set up Beamtalk toolchain")
        self.assertIn("matrix.shard == matrix.shards", s["with"]["rust-cache-save-if"])


class Partition(unittest.TestCase):
    FULL = {("a", "t1"), ("a", "t2"), ("b", "t3")}

    def test_a_partition_passes(self):
        self.assertEqual(cnp.problems(self.FULL, [{("a", "t1"), ("b", "t3")}, {("a", "t2")}]), [])

    def test_a_gap_fails(self):
        self.assertEqual(cnp.problems(self.FULL, [{("a", "t1")}, {("a", "t2")}]), ["b t3: in no shard"])

    def test_an_overlap_fails(self):
        found = cnp.problems(self.FULL, [{("a", "t1"), ("b", "t3")}, {("a", "t2"), ("a", "t1")}])
        self.assertEqual(found, ["a t1: in shard 1 and shard 2"])

    def test_a_stray_test_fails(self):
        found = cnp.problems(self.FULL, [self.FULL, {("c", "t4")}])
        self.assertEqual(found, ["c t4: in a shard but not the unsharded run"])

    def test_reads_only_matching_tests_from_a_listing(self):
        listing = {"rust-suites": {"a": {"testcases": {
            "run": {"filter-match": {"status": "matches"}},
            "other": {"filter-match": {"status": "mismatch", "reason": "partition"}},
        }}}}
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "list.json"
            path.write_text(json.dumps(listing))
            self.assertEqual(cnp.selected(path), {("a", "run")})


def linux_job():
    return yaml.safe_load(CI_YML.read_text())["jobs"]["test-rust"]


def ci_job(name):
    return yaml.safe_load(CI_YML.read_text())["jobs"][name]


def step_of(job, name):
    steps = [s for s in job["steps"] if s.get("name", "").startswith(name)]
    assert len(steps) == 1, f"one step named {name!r}, found {len(steps)}"
    return steps[0]


def linux_step(name):
    return step_of(linux_job(), name)


def ci_table_needs(job):
    return ci_table.load()["job"][job]["needs"]


def linux_rust_shards():
    return ci_table.shard_count(ci_table.load(), "test-rust")


class LinuxRustShards(unittest.TestCase):
    """ci.yml's `test-rust` job (BT-6076, ADR 0159 step A)."""

    def test_the_matrix_is_shards_one_to_the_tables_count(self):
        n = linux_rust_shards()
        self.assertGreaterEqual(n, 2)
        # Not a literal: the `changes` job turns the table row into the matrix.
        self.assertEqual(linux_job()["strategy"]["matrix"]["shard"], ci_table.matrix_expression("test-rust"))
        self.assertEqual(ci_table.shard_matrix(ci_table.load())["test-rust"], list(range(1, n + 1)))

    def test_the_count_is_set_once_in_the_table_and_the_justfile_reads_it(self):
        defs = re.findall(r"^linux_rust_shards :=.*$", JUSTFILE.read_text(), re.M)
        self.assertEqual(len(defs), 1)
        self.assertIn("ci-table count test-rust", defs[0])
        self.assertNotIn("shards", linux_job()["strategy"]["matrix"])

    def test_every_shard_runs_its_slice_from_the_build_and_builds_nothing(self):
        # BT-6090: the shard downloads the `build` job's artifacts and runs the run-only recipe.
        s = linux_step("Rust tests (shard)")
        self.assertNotIn("if", s)
        # Scoped to this step: the fixture readers' nextest run must not overwrite its JUnit report.
        self.assertEqual(s["env"], {"NEXTEST_PROFILE": "platform"})
        self.assertNotIn("env", linux_job())
        self.assertEqual(s["run"].strip(), 'just run-test-rust-shard "${{ matrix.shard }}"')
        self.assertEqual(ci_table_needs("test-rust")[1:], ["build", "build-rust-tests"])
        setup = linux_step("Setup Beamtalk toolchain")
        self.assertEqual(setup["with"]["from-build"], "true")
        self.assertEqual(setup["with"]["build-rust-tests"], "true")
        for step in linux_job()["steps"]:
            self.assertNotRegex(step.get("run", ""), r"just (build|test-rust-shard)\b|cargo (build|test)")

    def test_the_recipe_deals_slices_over_the_fast_tier(self):
        # BT-6089: the shard recipe is "pack the archive, run the run-only form, doctests";
        # the run-only form deals `slice:SHARD/N` of the fast filterset.
        text = JUSTFILE.read_text()
        self.assertRegex(
            text,
            r'(?m)^test-rust-shard SHARD: build-erlang pack-rust-tests \(run-test-rust-shard SHARD\) \(test-doctests SHARD\)$',
        )
        run = text[text.index("\nrun-test-rust-shard SHARD:"):]
        run = run[: run.index("\n\n", 1)]
        self.assertIn("'--filterset={{ fast_filterset }}'", run)
        self.assertIn("'--partition=slice:{{ SHARD }}/{{ linux_rust_shards }}'", run)

    def test_one_shard_proves_the_partition(self):
        s = linux_step("Shards cover every test once")
        self.assertEqual(s["if"], "matrix.shard == 2")
        self.assertEqual(s["run"].strip(), "just run-check-rust-linux-partition")
        self.assertRegex(
            JUSTFILE.read_text(),
            r'(?m)^run-check-rust-linux-partition: \(run-check-rust-partition fast_filterset "slice" linux_rust_shards\)$',
        )

    def test_the_hermetic_home_check_runs_once(self):
        # BT-6158: in a job that ends before the shards, not in one of them; never behind a path gate.
        jobs = yaml.safe_load(CI_YML.read_text())["jobs"]
        runs = [(name, step) for name, job in jobs.items() for step in job.get("steps", [])
                if "run-test-hermetic-home" in step.get("run", "")]
        self.assertEqual([name for name, _ in runs], ["test-integration-b"])
        self.assertEqual(runs[0][1]["run"], "just run-test-hermetic-home")
        self.assertEqual(runs[0][1]["if"], "${{ !cancelled() }}")

    def test_the_doctests_run_once_in_the_rust_test_build(self):
        # The run-only forms run no doctests (nextest and a bare test binary cannot), so the
        # `build-rust-tests` job runs them for every package, once. `test-doctests SHARD` (just_recipes.py
        # `doctests`) still runs them for shard 1 only, for the local `test-rust-shard`.
        self.assertEqual(step_of(ci_job("build-rust-tests"), "Doctests")["run"].strip(), "just test-doctests")
        script = (JUSTFILE.parent / "scripts/ci/just_recipes.py").read_text()
        self.assertIn('if args.shard and args.shard != "1":', script)

    def test_the_build_job_owns_the_checks_tied_to_the_build(self):
        # In a download-only job these would pass without checking anything (ADR 0159 decision 1).
        build = ci_job("build")
        runs = {s["run"].strip() for s in build["steps"] if "run" in s}
        for recipe in ("just build-plain", "just verify-generated-builtins", "just run-check-cli-reference", "just pack-plain"):
            self.assertIn(recipe, runs)
        # BT-6158: `build` compiles no Rust test target; `build-rust-tests` does that beside it.
        tests = {s["run"].strip() for s in ci_job("build-rust-tests")["steps"] if "run" in s}
        self.assertEqual(tests, {"just pack-rust-tests", "just test-doctests"})
        self.assertEqual(ci_job("build-rust-tests")["needs"], "changes")
        # The -spec check compiles the stdlib itself, so it holds over a download: a pull request
        # runs it there, once, and not in the job every test job waits for.
        self.assertFalse([r for r in runs if "dialyzer-specs" in r])
        specs = step_of(ci_job("test-integration-b"), "Dialyzer spec validation")
        self.assertEqual(specs["run"], "just run-dialyzer-specs")
        self.assertEqual(specs["if"], "${{ !cancelled() && github.event_name == 'pull_request' }}")
        # ... and no consumer repeats them.
        for name, job in yaml.safe_load(CI_YML.read_text())["jobs"].items():
            if name in ("build", "build-rust-tests"):
                continue
            for step in job.get("steps", []):
                self.assertNotRegex(step.get("run", ""), r"verify-generated-builtins|check-cli-reference|test-doctests", name)

    def test_a_job_that_downloads_the_rust_tests_needs_the_job_that_makes_them(self):
        # Without the `needs` it would start with `build` and fail at the download.
        for name, job in yaml.safe_load(CI_YML.read_text())["jobs"].items():
            setups = [s.get("with") or {} for s in job.get("steps", []) if "setup-beamtalk" in s.get("uses", "")]
            downloads = any(w.get("build-rust-tests") == "true" for w in setups)
            if name != "ci-ok":
                self.assertEqual("build-rust-tests" in job.get("needs", []), downloads, name)

    def test_the_shared_rust_cache_is_saved_from_main_by_the_build_jobs_only(self):
        # BT-4609's policy, unchanged: a PR restores main's entry. The shards no longer use the cache.
        # One entry each: without the dev-dependency features `build` compiles other dependencies.
        for job, key in (("build", "linux-plain"), ("build-rust-tests", "linux-test")):
            s = step_of(ci_job(job), "Setup Beamtalk toolchain")
            self.assertEqual(s["with"]["rust-cache-shared-key"], key)
            self.assertNotIn("rust-cache-save-if", s["with"])  # the action's default: `github.ref == 'refs/heads/main'`
        self.assertEqual(linux_step("Setup Beamtalk toolchain")["with"]["rust-cache"], "false")

    def test_the_job_name_tells_shards_apart_and_keeps_the_job_id(self):
        # `ci-ok` needs the job id `test-rust`: a matrix job's result is the worst of its legs.
        self.assertIn("matrix.shard", linux_job()["name"])
        self.assertIn("test-rust", yaml.safe_load(CI_YML.read_text())["jobs"]["ci-ok"]["needs"])

    def test_a_failed_shard_fails_ci_ok(self):
        jobs = yaml.safe_load(CI_YML.read_text())["jobs"]
        from ci_tool import ci_ok

        needs = {
            "changes": {"result": "success", "outputs": {"code": "true"}},
            "test-rust": {"result": "failure"},
        }
        self.assertEqual(ci_ok.verdict(needs, jobs), ["test-rust: failure"])
        needs["test-rust"]["result"] = "skipped"  # a skipped shard on a code PR reads as red
        self.assertEqual(ci_ok.verdict(needs, jobs), ["test-rust: skipped"])


class NightlyWindows(unittest.TestCase):
    """The nightly's Windows job is a matrix: its suites run side by side, none left out."""

    SUITES = {"test-benches-smoke", "run-test-stdlib", "run-test-bunit", "run-test-runtime",
              "run-test-integration", "run-test-mcp", "run-test-repl-protocol"}

    def setUp(self):
        self.jobs = yaml.safe_load(NIGHTLY_YML.read_text())["jobs"]
        self.job = self.jobs["windows"]

    def steps_of(self, part):
        """The steps leg PART runs. Only the two comparisons with `matrix.part` are known here."""
        steps = []
        for s in self.job["steps"]:
            found = re.search(r"matrix\.part (==|!=) '(\w+)'", s.get("if", ""))
            if not found or (found[2] == part) == (found[1] == "=="):
                steps.append(s)
        return steps

    def test_every_suite_runs_in_one_leg_after_its_build(self):
        ran = []
        for part in self.job["strategy"]["matrix"]["part"]:
            runs = [s.get("run", "").strip() for s in self.steps_of(part)]
            suites = [r for r in runs if r.removeprefix("just ") in self.SUITES]
            for suite in suites:
                self.assertLess(runs.index("just build-plain"), runs.index(suite), suite)
            ran += [r.removeprefix("just ") for r in suites]
        self.assertEqual(sorted(ran), sorted(self.SUITES))

    def test_one_leg_packages_and_tests_the_bundle(self):
        dist = [s.get("name") for s in self.steps_of("dist")]
        order = ["Package zip", "Check archive share/ data", "Ctrl-C and Subprocess open:, against the bundle",
                 "Upload artifact"]
        self.assertEqual([n for n in dist if n in order], order)
        for part in ("erlang", "live"):
            self.assertFalse(set(order) & {s.get("name") for s in self.steps_of(part)}, part)

    def test_a_red_leg_stops_the_publish(self):
        publish = self.jobs["publish-nightly"]
        self.assertIn("windows", publish["needs"])
        # `needs` alone no longer stops it (see NightlyLinuxArm): the condition has to name the job.
        self.assertIn("needs.windows.result == 'success'", publish["if"])
        self.assertIs(self.job["strategy"]["fail-fast"], False)
        for part in [self.job, *self.job["steps"]]:
            self.assertNotIn("continue-on-error", part)


class NightlyLinuxArm(unittest.TestCase):
    """The nightly goes out without its linux-arm64 package if that build fails, and without no other (BT-7443)."""

    def setUp(self):
        self.jobs = yaml.safe_load(NIGHTLY_YML.read_text())["jobs"]
        self.publish = self.jobs["publish-nightly"]

    def test_the_publish_waits_for_it_and_needs_every_other_job(self):
        terms = {t.strip() for t in self.publish["if"].strip().removeprefix("${{").removesuffix("}}").split("&&")}
        required = {f"needs.{job}.result == 'success'" for job in self.publish["needs"] if job != "linux-arm64"}
        self.assertIn("linux-arm64", self.publish["needs"])
        self.assertEqual(terms, required | {"!cancelled()", "github.ref == 'refs/heads/main'"})

    def test_the_package_is_used_before_it_is_handed_over(self):
        steps = self.jobs["linux-arm64"]["steps"]
        self.assertIn("smoke-package.sh nightly", steps[-2]["run"])
        self.assertIn("actions/upload-artifact@", steps[-1]["uses"])
        self.assertEqual(self.jobs["linux-arm64"]["runs-on"], "ubuntu-24.04-arm")

    @unittest.skipIf(os.name == "nt", "runs a step of a Linux job")
    def test_the_asset_list_may_lack_only_this_package(self):
        script, = (s["run"] for s in self.publish["steps"] if s.get("name") == "Assert the asset list")
        others = ["linux-x86_64.tar.gz", "macos-arm64.tar.gz", "macos-x86_64.tar.gz", "windows-x86_64.zip"]
        arm = "linux-arm64.tar.gz"

        def passes(packages, extra=()):
            with tempfile.TemporaryDirectory() as tmp:
                files = Path(tmp) / "dist-artifacts"
                files.mkdir()
                for name in [*packages, *(f"{p}.sha256" for p in packages), *extra]:
                    (files / f"beamtalk-nightly-{name}").touch()
                run = subprocess.run(["bash", "-c", script], cwd=tmp, capture_output=True, text=True, check=False)
            return run.returncode == 0

        self.assertTrue(passes([*others, arm]))
        self.assertTrue(passes(others))
        self.assertFalse(passes(others, [arm]), "without its checksum")
        self.assertFalse(passes([*others[1:], arm]))
        self.assertFalse(passes([*others, arm], ["linux-riscv64.tar.gz"]))


class Slowest(unittest.TestCase):
    def test_ranks_tests_and_binaries(self):
        xml = """<testsuites>
          <testsuite name="crate::bin_a"><testcase name="fast" time="1.0"/><testcase name="slow" time="9.5"/></testsuite>
          <testsuite name="crate::bin_b"><testcase name="mid" time="4.0"/></testsuite>
        </testsuites>"""
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "junit.xml"
            path.write_text(xml)
            out = slowest.render(path, "T", 1, 2)
        self.assertIn("| crate::bin_a | 2 | 10 |", out)
        self.assertNotIn("| crate::bin_b | 1 |", out)
        self.assertLess(out.index("`slow`"), out.index("`mid`"))
        self.assertNotIn("`fast`", out)


if __name__ == "__main__":
    unittest.main()
