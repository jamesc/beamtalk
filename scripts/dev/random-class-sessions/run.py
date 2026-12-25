#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Many sessions, three at a time: run.py FROM TO [STEPS]. See README.md."""
import os, subprocess, sys
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
STEPS = sys.argv[3] if len(sys.argv) > 3 else "25"


def session(seed):
    out = subprocess.run(
        [sys.executable, f"{HERE}/session.py", str(seed), STEPS],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
    ).stdout
    return seed, out


with ThreadPoolExecutor(3) as pool:
    results = list(pool.map(session, range(int(sys.argv[1]), int(sys.argv[2]) + 1)))
bad = [(seed, out) for seed, out in results if not out.rstrip().endswith("BAD 0")]
print(len(results), "sessions,", len(results) - len(bad), "clean")
for seed, out in bad:
    print("== seed", seed)
    print("\n".join(line[:700] for line in out.split("\n")))
sys.exit(1 if bad else 0)
