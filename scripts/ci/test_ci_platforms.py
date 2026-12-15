# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""platform-checks.yml's (ci-platforms.yml and nightly.yml call it) macOS platform-check shards run every test once (BT-5771).

The macOS leg runs `just test-rust-platform` as nextest `count:i/N` partitions
across N jobs. These tests pin that:

* the macOS matrix entries are shards 1..N of one N (N >= 2, the table's
  `platform-checks-macos` entry), and every other OS runs unsharded;
* an unsharded leg runs the whole subset and lints; a shard runs its
  partition, and the last shard lints;
* shard 1 runs the partition check with the same N, and only one shard saves
  the Rust cache the shards share;
* ci.yml's Linux `test-rust` job (BT-6076) is a matrix of shards 1..N, N being
  the `test-rust` row of scripts/ci/ci-table.toml (which the Justfile's
  `linux_rust_shards` reads too), each running `just test-rust-shard`,
  with the doctests' shard, the partition proof and the hermetic-home check
  each in exactly one shard;
* `bt-ci nextest-partition` (scripts/ci/ci_tool/nextest_partition.py) rejects a gap, an overlap or a stray
  test, and scripts/ci/nextest_slowest.py reads a nextest JUnit report.
"""

import json
import re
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
JUSTFILE = ROOT / "Justfile"


def job():
    return yaml.safe_load(PLATFORMS_YML.read_text())["jobs"]["platform-check"]


def step(name):
    steps = [s for s in job()["steps"] if s.get("name") == name or s.get("name", "").startswith(name + " (BT-")]
    assert len(steps) == 1, f"one step named {name!r}, found {len(steps)}"
    return steps[0]


class Matrix(unittest.TestCase):
    def test_macos_shards_are_one_to_n(self):
        include = job()["strategy"]["matrix"]["include"]
        mac = [e for e in include if e["os"].startswith("macos")]
        self.assertGreaterEqual(len(mac), 2)
        counts = {e["shards"] for e in mac}
        self.assertEqual(len(counts), 1, "every macOS shard names the same shard count")
        n = counts.pop()
        self.assertEqual(n, ci_table.load()["other"]["platform-checks-macos"]["shards"])
        self.assertEqual(sorted(e["shard"] for e in mac), list(range(1, n + 1)))

    def test_other_oses_run_unsharded(self):
        include = job()["strategy"]["matrix"]["include"]
        others = [e for e in include if not e["os"].startswith("macos")]
        self.assertTrue(others)
        for e in others:
            self.assertNotIn("shard", e, e["os"])
            self.assertNotIn("shards", e, e["os"])

    def test_job_name_tells_shards_apart(self):
        self.assertIn("matrix.shard", job()["name"])


class Steps(unittest.TestCase):
    def test_unsharded_legs_run_the_whole_subset(self):
        s = step("Build, lint, and fast tests")
        self.assertEqual(s["if"], "${{ !matrix.shard }}")
        self.assertEqual(s["run"].strip(), "just build platform-lint test-rust-platform")

    def test_a_shard_runs_its_partition_and_the_last_lints(self):
        s = step("Build, lint, and fast tests (shard)")
        self.assertEqual(s["if"], "${{ matrix.shard }}")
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
        self.assertIn("(!matrix.shard || matrix.shard == matrix.shards)", s["with"]["rust-cache-save-if"])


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
        self.assertIn("build", ci_table_needs("test-rust"))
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
            r'(?m)^test-rust-shard SHARD: pack-rust-tests \(run-test-rust-shard SHARD\) \(test-doctests SHARD\)$',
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

    def test_the_hermetic_home_check_runs_in_one_shard(self):
        self.assertEqual(linux_step("CLI tests do not touch the real HOME")["if"], "matrix.shard == 1")

    def test_the_doctests_run_once_in_the_build_job(self):
        # The run-only forms run no doctests (nextest and a bare test binary cannot), so the
        # `build` job runs them for every package, once. `test-doctests SHARD` (just_recipes.py
        # `doctests`) still runs them for shard 1 only, for the local `test-rust-shard`.
        self.assertEqual(step_of(ci_job("build"), "Doctests")["run"].strip(), "just test-doctests")
        script = (JUSTFILE.parent / "scripts/ci/just_recipes.py").read_text()
        self.assertIn('if args.shard and args.shard != "1":', script)

    def test_the_build_job_owns_the_checks_tied_to_the_build(self):
        # In a download-only job these would pass without checking anything (ADR 0159 decision 1).
        build = ci_job("build")
        runs = {s["run"].strip() for s in build["steps"] if "run" in s}
        for recipe in ("just verify-generated-builtins", "just check-cli-reference", "just test-doctests", "just pack-build"):
            self.assertIn(recipe, runs)
        self.assertEqual(step_of(build, "Dialyzer spec validation")["if"], "github.event_name == 'pull_request'")
        # ... and no consumer repeats them.
        for name, job in yaml.safe_load(CI_YML.read_text())["jobs"].items():
            if name == "build":
                continue
            for step in job.get("steps", []):
                self.assertNotRegex(step.get("run", ""), r"verify-generated-builtins|check-cli-reference|test-doctests", name)

    def test_the_shared_rust_cache_is_saved_from_main_by_the_build_job_only(self):
        # BT-4609's policy, unchanged: a PR restores main's entry. The shards no longer use the cache.
        s = step_of(ci_job("build"), "Setup Beamtalk toolchain")
        self.assertEqual(s["with"]["rust-cache-shared-key"], "linux-test")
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
