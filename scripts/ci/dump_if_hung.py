#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Run a command; if it is still running after SECONDS, print what its processes wait for and fail.

`check-rust-partition.sh` lists an archive's tests with it. That takes seconds, but three times it
never ended. The third dump showed a test binary blocked on its full stdout pipe and a nextest that no
longer read it: a wake-up lost in nextest's tokio, mended by an update (BT-7272, see
`.github/actions/install-nextest`). A hang is a failure here, not a reason to try again.

Usage: dump_if_hung.py SECONDS COMMAND [ARG ...]
"""
import os
import shutil
import signal
import subprocess
import sys
from pathlib import Path


def descendants(pid):
    """`pid` and every process below it, parents first (Linux)."""
    children = {}
    for stat in Path("/proc").glob("[0-9]*/stat"):
        try:
            # The command name, in parentheses, may hold spaces.
            parent = int(stat.read_text(errors="replace").rpartition(")")[2].split()[1])
        except OSError:
            continue  # it has ended
        children.setdefault(parent, []).append(int(stat.parent.name))
    found = [pid]
    for each in found:
        found += sorted(children.get(each, []))
    return found


def read(path):
    try:
        return path.read_text(errors="replace").replace("\0", " ").strip()
    except OSError as error:
        return f"({error.strerror})"


def as_root(*command):
    """The output of `command`; the CI runner's user has sudo without a password."""
    if os.geteuid() != 0:
        command = ("sudo", "-n", *command)
    try:
        done = subprocess.run(command, capture_output=True, text=True, errors="replace", timeout=30)
    except (OSError, subprocess.TimeoutExpired) as error:
        return f"({error})"
    return (done.stdout or done.stderr).strip()


def describe(pid):
    proc = Path(f"/proc/{pid}")
    lines = [f"=== {pid}: {read(proc / 'cmdline')[:300]}"]
    lines += [line for line in read(proc / "status").splitlines()
              if line.startswith(("State:", "PPid:", "VmRSS:", "SigBlk:", "SigIgn:", "ShdPnd:"))]
    for task in sorted(proc.glob("task/*")):
        lines.append(f"  thread {task.name} ({read(task / 'comm')}): wchan {read(task / 'wchan')}, syscall {read(task / 'syscall')}")
        lines += [f"    {line}" for line in as_root("cat", str(task / "stack")).splitlines()]
    for fd in sorted(proc.glob("fd/*")):
        try:
            lines.append(f"  fd {fd.name} -> {os.readlink(fd)}")
        except OSError:
            pass
    if shutil.which("gdb"):  # not installed for this: the kernel stacks above need nothing
        lines.append(as_root("gdb", "-p", str(pid), "-batch", "-ex", "thread apply all backtrace"))
    return "\n".join(lines)


def main(argv):
    seconds, command = float(argv[0]), argv[1:]
    # Without a handler these two end the script at once and leave the command running.
    for stop in (signal.SIGTERM, signal.SIGHUP):
        signal.signal(stop, lambda number, _frame: sys.exit(128 + number))
    child = subprocess.Popen(command)
    try:
        return child.wait(timeout=seconds)
    except subprocess.TimeoutExpired:
        print(f"❌ still running after {seconds:g} s: {' '.join(command)[:300]}", file=sys.stderr)
        for pid in descendants(child.pid):
            print(describe(pid), file=sys.stderr)
        return 124
    finally:
        # On a hang, and when this script itself is stopped.
        if child.poll() is None:
            # Each process, not the group: nextest may give a test binary a group of its own.
            for pid in descendants(child.pid):
                try:
                    os.kill(pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass  # it has ended
            child.wait()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
