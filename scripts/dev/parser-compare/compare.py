# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Compares two compilers on the programs below DIR: compare.py OLD NEW DIR.

Runs `fmt-check` of each `beamtalk` binary on every file and lists the files that only one of
them rejects, and those that both accept but format differently. Exits 1 if there are any.
"""
import concurrent.futures
import os
import pathlib
import subprocess
import sys

old, new, root = sys.argv[1:]


def run(job):
    binary, path = job
    env = {**os.environ, "NO_COLOR": "1"}
    done = subprocess.run([binary, "fmt-check", path], capture_output=True, text=True, env=env)
    # Separately: the order in which the two streams arrive is not fixed.
    return "REJECT" if "has parse errors" in done.stderr + done.stdout else (done.stdout, done.stderr)


files = sorted(str(p) for p in pathlib.Path(root).rglob("*.bt"))
if not files:
    sys.exit(f"no .bt files below {root}")
with concurrent.futures.ThreadPoolExecutor(os.cpu_count()) as pool:
    before = list(pool.map(run, [(old, f) for f in files]))
    after = list(pool.map(run, [(new, f) for f in files]))
found = {"only new rejects": [], "only old rejects": [], "format differs": []}
for file, b, a in zip(files, before, after):
    if a != b:
        kind = "only new rejects" if a == "REJECT" else "only old rejects" if b == "REJECT" else "format differs"
        found[kind].append(os.path.relpath(file, root))
print(f"{len(files)} files, old rejects {before.count('REJECT')}")
for kind, names in found.items():
    print(f"{kind}: {len(names)}")
    for name in names:
        print(f"  {name}")
sys.exit(any(found.values()))
