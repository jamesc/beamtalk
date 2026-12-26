#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Random class sessions of every kind: run.py [--count N] [--seed S] [--kinds edits,sends,constructors] [--steps K] [--jobs J] [--bt PATH] [--out DIR].

The seed is today's date by default (20261226000 and up), so that every day runs other sessions. See README.md.
"""
import argparse, collections, concurrent.futures as cf, datetime, os, re, signal, subprocess, sys, tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
RUNNING = {}


def session(kind, seed, o):
    out = f"{o.out}/{kind}-{seed}"
    p = subprocess.Popen([sys.executable, f"{HERE}/{kind}.py", str(seed), "--steps", str(o.steps), "--bt", o.bt, "--out", out],
                         stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, start_new_session=True)
    RUNNING[p.pid] = p
    try: text = p.communicate(timeout=1800)[0]
    except subprocess.TimeoutExpired:
        os.killpg(p.pid, signal.SIGINT)  # a session stops its workspace
        try: text = p.communicate(timeout=120)[0]
        except subprocess.TimeoutExpired: os.killpg(p.pid, signal.SIGKILL); text = p.communicate()[0]
        text += "\nFOUND the session hangs"
    finally: RUNNING.pop(p.pid, None)
    return kind, seed, out, p.returncode, text


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--count", type=int, default=50, help="sessions of each kind"); ap.add_argument("--seed", type=int, default=int(f"{datetime.date.today():%Y%m%d}000"))
    ap.add_argument("--kinds", default="edits,sends,constructors"); ap.add_argument("--steps", type=int, default=25); ap.add_argument("--jobs", type=int, default=3)
    ap.add_argument("--bt", default="beamtalk"); ap.add_argument("--out", help="a new directory by default")
    o = ap.parse_args()
    o.out = o.out or tempfile.mkdtemp(prefix="random-class-sessions-"); o.bt = os.path.abspath(o.bt) if "/" in o.bt else o.bt
    with open(f"{HERE}/known.txt") as f: known = [l.rstrip("\n").split("\t") for l in f if l.strip() and l[0] != "#"]
    tally, total, bad = collections.Counter(), collections.Counter(), 0
    for sig in (signal.SIGINT, signal.SIGTERM): signal.signal(sig, signal.default_int_handler)  # a background job ignores SIGINT
    pool = cf.ThreadPoolExecutor(o.jobs)
    jobs = [pool.submit(session, k, i, o) for i in range(o.seed, o.seed + o.count) for k in o.kinds.split(",")]
    try:
        for j in cf.as_completed(jobs):
            kind, seed, out, rc, text = j.result(); total[kind] += 1
            found = re.split(r"^(?=FOUND )", text, flags=re.M)[1:]
            why = [next((w for p, w in known if re.search(p, f)), None) for f in found]
            if rc == 0: continue
            if found and all(why): tally[why[0]] += 1; continue
            bad += 1; print(f"\n{kind} {seed}, in {out}\n{text.rstrip()}", flush=True)
    except KeyboardInterrupt:
        pool.shutdown(wait=False, cancel_futures=True)
        for p in list(RUNNING.values()): os.killpg(p.pid, signal.SIGINT)  # a session stops its workspace
        raise SystemExit("interrupted")
    print("\n" + ", ".join(f"{n} sessions of {k}" for k, n in total.items()) + f": {bad} with something new, {sum(tally.values())} ended by a known difference")
    for w, n in tally.most_common(): print(f"  {n:4} {w}")
    sys.exit(1 if bad else 0)


if __name__ == "__main__": main()
