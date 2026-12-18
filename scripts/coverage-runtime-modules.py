#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Print line coverage per Erlang runtime module, lowest first (BT-6413).

Reads the covertool XML that `just coverage-runtime` already writes
(runtime/_build/test/covertool/*.covertool.xml) -- one EUnit run, no new
measurement. A measurement, not a gate: always exits 0.

Columns: coverage %, covered/executable lines (cover's own "lines"),
file lines (`wc -l` of the .erl source), app, module.
"""

import glob
import os
import sys
import xml.etree.ElementTree as ET


def modules(covertool_dir):
    for path in sorted(glob.glob(os.path.join(covertool_dir, "*.covertool.xml"))):
        app = os.path.basename(path).replace(".covertool.xml", "")
        for cls in ET.parse(path).getroot().iter("class"):
            lines = cls.findall("./lines/line")
            valid = len(lines)
            covered = sum(1 for ln in lines if int(ln.get("hits", "0")) > 0)
            src = cls.get("filename", "")
            try:
                with open(src, "rb") as f:
                    size = sum(1 for _ in f)
            except OSError:
                size = 0
            pct = 100.0 * covered / valid if valid else 100.0
            yield pct, covered, valid, size, app, cls.get("name")


def main():
    d = sys.argv[1] if len(sys.argv) > 1 else "runtime/_build/test/covertool"
    rows = sorted(modules(d))
    if not rows:
        print(f"no covertool XML in {d}; run `just coverage-runtime` first", file=sys.stderr)
        return 1
    print(f"{'line%':>6} {'covered/exec':>13} {'file lines':>10}  {'app':<22} module")
    for pct, cov, valid, size, app, name in rows:
        print(f"{pct:6.1f} {f'{cov}/{valid}':>13} {size:10d}  {app:<22} {name}")
    cov = sum(r[1] for r in rows)
    valid = sum(r[2] for r in rows)
    print(f"{100.0 * cov / valid:6.1f} {f'{cov}/{valid}':>13} {sum(r[3] for r in rows):10d}  TOTAL ({len(rows)} modules)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
