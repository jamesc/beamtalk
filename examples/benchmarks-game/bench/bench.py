#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Time the Beamtalk ports against the Game's Erlang programs and our Elixir
transliterations of them, and print the README table.

    bench/bench.py [--runs N] [--scale smoke|default|game] [program ...]

Every number is wall-clock for one OS process with its stdout discarded, minus
the wall-clock of a do-nothing program started the same way (VM start-up and
code loading), best of N runs. Nothing here runs in CI.
"""
import argparse
import os
import platform
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

PKG = Path(__file__).resolve().parent.parent
WORK = PKG / "_build" / "bench"

# name -> (Beamtalk class, Erlang module, Elixir module, sizes, stdin?)
# sizes: smoke (a second or so), default (what the README table uses), game
# (the Game's own input; hours for most Beamtalk ports).
PROGRAMS = {
    "binary-trees": ("BinaryTrees", "binarytrees", "BinaryTrees", dict(smoke=10, default=20, game=21), False),
    "fannkuch-redux": ("FannkuchRedux", "fannkuchredux", "FannkuchRedux", dict(smoke=7, default=10, game=12), False),
    "fasta": ("Fasta", "fasta", "Fasta", dict(smoke=1000, default=1_000_000, game=25_000_000), False),
    "k-nucleotide": ("KNucleotide", "knucleotide", "KNucleotide", dict(smoke=1000, default=250_000, game=25_000_000), True),
    "mandelbrot": ("Mandelbrot", "mandelbrot", "Mandelbrot", dict(smoke=200, default=2000, game=16000), False),
    "n-body": ("NBody", "nbody", "NBody", dict(smoke=1000, default=1_000_000, game=50_000_000), False),
    "pidigits": ("PiDigits", "pidigits", "PiDigits", dict(smoke=30, default=10000, game=10000), False),
    "regex-redux": ("RegexRedux", "regexredux", "RegexRedux", dict(smoke=1000, default=500_000, game=5_000_000), True),
    "reverse-complement": ("Revcomp", "revcomp", "Revcomp", dict(smoke=1000, default=250_000, game=25_000_000), True),
    "spectral-norm": ("SpectralNorm", "spectralnorm", "SpectralNorm", dict(smoke=100, default=2000, game=5500), False),
}


def run(cmd, stdin=None, **kw):
    t = time.perf_counter()
    with open(os.devnull, "wb") as null:
        r = subprocess.run(cmd, stdin=stdin, stdout=null, stderr=subprocess.PIPE, cwd=PKG, **kw)
    elapsed = time.perf_counter() - t
    if r.returncode != 0:
        sys.exit(f"failed: {' '.join(map(str, cmd))}\n{r.stderr.decode()[-2000:]}")
    return elapsed


def best(cmd, runs, stdin_path=None):
    times = []
    for _ in range(runs):
        if stdin_path:
            with open(stdin_path, "rb") as f:
                times.append(run(cmd, stdin=f))
        else:
            times.append(run(cmd))
    return min(times)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--runs", type=int, default=3)
    ap.add_argument("--scale", choices=["smoke", "default", "game"], default="default")
    ap.add_argument("programs", nargs="*", default=list(PROGRAMS))
    args = ap.parse_args()

    ebin, xbin = WORK / "erlang", WORK / "elixir"
    for d in (ebin, xbin):
        d.mkdir(parents=True, exist_ok=True)
    subprocess.run(["beamtalk", "build"], cwd=PKG, check=True, stdout=subprocess.DEVNULL)
    subprocess.run(["erlc", "-o", str(ebin), *map(str, (PKG / "reference/erlang").glob("*.erl"))],
                   check=True, stderr=subprocess.DEVNULL)
    subprocess.run(["elixirc", "-o", str(xbin), *map(str, (PKG / "reference/elixir").glob("*.ex"))],
                   check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

    base_bt = best(["beamtalk", "run", "Baseline", "main:"], args.runs)
    base_erl = best(["erl", "-noshell", "-pa", str(ebin), "-eval", "halt()."], args.runs)
    base_ex = best(["elixir", "-pa", str(xbin), "-e", ""], args.runs)

    otp = subprocess.run(["erl", "-noshell", "-eval",
                          'io:format("~s",[erlang:system_info(otp_release)]),halt().'],
                         capture_output=True, text=True).stdout
    cpu = platform.processor() or platform.machine()
    try:
        cpu = next(l.split(":", 1)[1].strip() for l in open("/proc/cpuinfo") if l.startswith("model name"))
    except (OSError, StopIteration):
        pass
    print(f"Machine: {cpu}, {os.cpu_count()} cores, {platform.system()} {platform.release()}; OTP {otp}")
    print(f"Start-up subtracted: Beamtalk {base_bt:.2f}s, Erlang {base_erl:.2f}s, Elixir {base_ex:.2f}s\n")
    print("| Program | Input | Beamtalk | Erlang | Elixir | Beamtalk / Erlang |")
    print("|---|---|---|---|---|---|")

    with tempfile.TemporaryDirectory() as tmp:
        for name in args.programs:
            cls, emod, xmod, sizes, wants_stdin = PROGRAMS[name]
            n = sizes[args.scale]
            stdin_path = None
            if wants_stdin:
                stdin_path = Path(tmp) / f"fasta-{n}.txt"
                with open(stdin_path, "wb") as f:
                    subprocess.run(["erl", "-noshell", "-pa", str(ebin), "-eval",
                                    f'fasta:main(["{n}"]), halt().'], stdout=f, check=True)
            bt = best(["beamtalk", "run", cls, "main:", str(n)], args.runs, stdin_path) - base_bt
            earg = '["x"]' if emod == "revcomp" else ('[]' if wants_stdin else f'["{n}"]')
            er = best(["erl", "-noshell", "-pa", str(ebin), "-eval", f"{emod}:main({earg}), halt()."],
                      args.runs, stdin_path) - base_erl
            xarg = "[]" if wants_stdin else f'["{n}"]'
            ex = best(["elixir", "-pa", str(xbin), "-e", f"{xmod}.main({xarg})"],
                      args.runs, stdin_path) - base_ex
            ratio = f"{bt / er:.1f}x" if er >= 0.05 else "n/a (too fast to time)"
            print(f"| {name} | {n:,} | {bt:.2f}s | {er:.2f}s | {ex:.2f}s | {ratio} |", flush=True)


if __name__ == "__main__":
    main()
