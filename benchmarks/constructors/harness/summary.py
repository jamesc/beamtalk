#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Reads run.sh output with several layouts; prints each row's median and range over them."""
import statistics
import sys

rows = {}
for line in sys.stdin:
    cells = [c.strip() for c in line.strip().strip("|").split("|")]
    if len(cells) == 4 and cells[1].replace(".", "").replace("-", "").isdigit():
        rows.setdefault(cells[0], []).append([float(c) for c in cells[1:]])
print("| send | ns (median of layouts) | ns, range over layouts | reductions |\n|---|--:|--:|--:|")
for label, runs in rows.items():
    med = [r[0] for r in runs]
    print(f"| {label} | {statistics.median(med):.0f} | {min(med):.0f}-{max(med):.0f} | {statistics.median(r[2] for r in runs):.1f} |")
