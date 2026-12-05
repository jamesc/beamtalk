# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""ci-platforms.yml's macOS platform-check shards run every test once (BT-5771).

The macOS leg runs `just test-rust-platform` as nextest `count:i/N` partitions
across N jobs. These tests pin that:

* the macOS matrix entries are shards 1..N of one N (N >= 2), and every other
  OS runs unsharded;
* an unsharded leg runs the whole subset and lints; a shard runs its
  partition, and the last shard lints;
* shard 1 runs the partition check with the same N, and only one shard saves
  the Rust cache the shards share;
* scripts/ci/check_nextest_partition.py rejects a gap, an overlap or a stray
  test, and scripts/ci/nextest_slowest.py reads a nextest JUnit report.
"""

import json
import tempfile
import unittest
from pathlib import Path

import yaml

import check_nextest_partition as cnp
import nextest_slowest as slowest

ROOT = Path(__file__).resolve().parents[2]
PLATFORMS_YML = ROOT / ".github/workflows/ci-platforms.yml"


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
        s = step("Cache Rust dependencies")
        self.assertIn("(!matrix.shard || matrix.shard == matrix.shards)", s["with"]["save-if"])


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
