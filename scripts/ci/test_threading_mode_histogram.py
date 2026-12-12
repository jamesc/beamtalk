#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Tests for threading-mode-histogram.py (BT-6010)."""
import importlib.util
import io
import contextlib
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
FIXTURE = HERE / "fixtures" / "threading-mode-census.txt"

spec = importlib.util.spec_from_file_location("hist", HERE / "threading-mode-histogram.py")
hist = importlib.util.module_from_spec(spec)
spec.loader.exec_module(hist)

# One census line per method kind; the duplicated closure line counts once, and
# the closure and class-method lines share `scope=ClassMethod` (the bug: the
# verifier's scope cannot tell them apart).
EXPECTED = """\
ThreadingMode histogram: 5 distinct Threaded/ConditionalLoop nodes
                   DirectParams      TupleAcc      StateAcc    total
  actor method                1             0             0        1
  actor closure               0             1             0        1
  class method                0             0             1        1
  value type                  0             1             0        1
  REPL                        0             0             1        1
  all                         1             2             2        5
  StateAcc fallback reasons:
    1  class method NoLocals
    1  REPL         ReplBindings"""


def run(path):
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf):
        hist.main([str(path)])
    return buf.getvalue().rstrip("\n")


def squash(text):
    return [" ".join(line.split()) for line in text.splitlines()]


class Histogram(unittest.TestCase):
    def test_one_row_per_kind(self):
        self.assertEqual(squash(run(FIXTURE)), squash(EXPECTED))

    def test_actor_rows_are_not_folded_into_class_method(self):
        nodes = hist.read_nodes(FIXTURE)
        _, _, by_kind_mode, _ = hist.render(nodes)
        self.assertEqual(by_kind_mode[("ActorClosure", "TupleAcc")], 1)
        self.assertEqual(by_kind_mode[("ActorMethod", "DirectParams")], 1)
        self.assertEqual(by_kind_mode[("ClassMethod", "TupleAcc")], 0)

    def test_every_kind_has_a_fixture_line(self):
        kinds = {n[2] for n in hist.read_nodes(FIXTURE)}
        self.assertEqual(kinds, {k for k, _ in hist.KINDS if k != "Other"})


if __name__ == "__main__":
    unittest.main()
