#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""BT-3695: toolchain wall times for one scratch package built by build.sh / build_package_tests.sh.

  toolchain.py <beamtalk binary> <package dir> [reps=5]

Prints one TSV row per phase: median / min / max wall ms over <reps> runs.
  check          `beamtalk check`            parse + semantic analysis (no codegen, no erlc)
  build-force    `beamtalk build --force`    everything: front end, codegen, erlc, packaging
  build-noop     `beamtalk build`            nothing changed (the cost of finding out)
  build-1file    `beamtalk build` after appending a comment to one source file
  erlc-only      `erlc +from_core` over the package's .core files (the BEAM phase alone)
The package dir is a scratch copy: the one-file change is made and undone in it.
"""
import glob
import os
import statistics
import subprocess
import sys
import time


def run(cmd, cwd):
    t = time.perf_counter()
    subprocess.run(cmd, cwd=cwd, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, check=True)
    return (time.perf_counter() - t) * 1000


def row(name, samples):
    print("\t".join([name, f"{statistics.median(samples):.0f}", f"{min(samples):.0f}", f"{max(samples):.0f}",
                     ",".join(f"{s:.0f}" for s in samples)]), flush=True)


def main():
    bt, pkg = os.path.realpath(sys.argv[1]), os.path.realpath(sys.argv[2])
    reps = int(sys.argv[3]) if len(sys.argv) > 3 else 5
    print("phase\tmedian_ms\tmin_ms\tmax_ms\truns_ms")
    run([bt, "build", "--force"], pkg)  # warm the file cache and any dep resolution
    row("check", [run([bt, "check"], pkg) for _ in range(reps)])
    row("build-force", [run([bt, "build", "--force"], pkg) for _ in range(reps)])
    row("build-noop", [run([bt, "build"], pkg) for _ in range(reps)])
    src = sorted(f for f in glob.glob(os.path.join(pkg, "src", "**", "*.bt"), recursive=True) if "__tests" not in f)[0]
    orig = open(src).read()
    samples = []
    try:
        for i in range(reps):
            open(src, "w").write(orig + f"\n// bt-3695 touch {i}\n")
            samples.append(run([bt, "build"], pkg))
    finally:
        open(src, "w").write(orig)
    row("build-1file", samples)
    run([bt, "build", "--force"], pkg)
    cores = sorted(glob.glob(os.path.join(pkg, "_build", "dev", "ebin", "*.core")))
    out = os.path.join(pkg, "_erlc_out")
    os.makedirs(out, exist_ok=True)
    row(f"erlc-only({len(cores)} cores)", [run(["erlc", "+from_core", "-o", out] + cores, pkg) for _ in range(reps)])


main()
