# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`just test-os-dependent`: the tests that depend on the operating system, and no others.

CI runs it on macOS (BT-6871, BT-6879). `[gate.os_dependent]` of
ci-table.toml is the one list: its patterns decide when the job runs, and the test
files and fixtures they match are what it runs. A file the patterns do not match
still runs on Linux on every pull request and in the nightly on every platform.
`test_os_tests.py` fails when a test file uses an operating-system API and is in
neither the list nor its list of exceptions.

The body is here and not in just_recipes.py so that the gate can name it: a change
to this file starts the job.
"""

import argparse
import contextlib
import itertools
import os
import shlex
import shutil
import subprocess
import sys
import time
from pathlib import Path

# The Justfile runs this with `-I`, which leaves the script's directory off the path.
sys.path.insert(0, str(Path(__file__).resolve().parent))

import just_recipes as j  # noqa: E402
from ci_tool import ci_table  # noqa: E402

# Where the selected BUnit files are copied to. `beamtalk test` takes one file or one
# directory, and compiles every fixture it can see on each run; a directory with its
# own `fixtures/` compiles those alone (seconds instead of minutes).
BUNIT_RUN_DIR = "stdlib/test/os_dependent_run"

# The Rust tests, as (crate, `cargo test` arguments): beamtalk-exec, and the code that tells
# whether a workspace node's process is alive and ends it (BT-6944). The gate names
# the source files that hold them; `test_os_tests.py` checks the two agree.
#
# `--workspace` with named targets, not `-p`: cargo picks the features of the dependencies
# from the packages selected, so each `-p` built its own set of them, and the compiler crates
# for the CLI once more. The whole workspace is what `just build` selects, so the dependencies
# come from the cache platform-check saves (BT-6978). `--lib` would build the library tests of
# every crate, so beamtalk-workspace, which has few dependencies, keeps `-p`.
RUST_TESTS = (
    ("beamtalk-exec", ("--workspace", "--bin", "beamtalk-exec", "--test", "port_protocol")),
    ("beamtalk-workspace", ("-p", "beamtalk-workspace", "--lib", "pid_liveness::")),
    ("beamtalk-cli", ("--workspace", "--bin", "beamtalk", "--",
                      *(f"commands::workspace::{module}::"
                        for module in ("cli", "lifecycle", "node_state", "process", "shutdown")))),
)

BINS = ("beamtalk", "beamtalk-compiler-port", "beamtalk-exec")


def matching(root, table, pattern):
    """Repository-relative files under `root` that match `pattern` and the gate."""
    paths = (p.relative_to(root).as_posix() for p in sorted(root.glob(pattern)) if p.is_file())
    return [p for p in paths if ci_table.gate_matches(table, "os_dependent", [p])]


def selection(root=j.ROOT):
    """(EUnit modules, BUnit test files, BUnit fixture files) the gate names."""
    table = ci_table.load(j.ROOT)
    modules = [Path(p).stem for p in matching(root, table, "runtime/apps/*/test/*_tests.erl")]
    tests = [p for p in matching(root, table, "stdlib/test/**/*.bt")
             # A run that was killed leaves its copies behind, and the gate matches those too.
             if not p.startswith(("stdlib/test/fixtures/", BUNIT_RUN_DIR + "/"))]
    return modules, tests, matching(root, table, "stdlib/test/fixtures/**/*")


def build():
    """The three binaries the tests run, and the stdlib; `just` has built the runtime."""
    bins = [arg for name in BINS for arg in ("--bin", name)]
    return (j.run(["cargo", "build", "--quiet", *bins], cwd=j.ROOT)
            or j.run([str(debug_dir() / f"beamtalk{j.EXE}"), "build-stdlib", "--quiet", "--warnings-as-errors"],
                     cwd=j.ROOT, env=j.beamtalk_env()))


def debug_dir():
    return Path(os.environ.get("CARGO_TARGET_DIR") or j.ROOT / "target").resolve() / "debug"


@contextlib.contextmanager
def rust_tests_compiling():
    """Compile the Rust tests while the block runs, at the lowest priority.

    EUnit leaves cores idle (its build is mostly serial, and one module runs much longer than the
    others), while the CLI's tests take two minutes to compile and seconds to run. The stages
    after it still call cargo themselves, so an error here is reported there.

    Not a crate with a `--test` target: for that, cargo builds the crate's own binary again, with
    the dev-dependencies' features, over the one the Erlang tests are running.
    """
    if j.IS_WINDOWS:  # no `nice`
        yield
        return
    script = " && ".join(shlex.join(["cargo", "test", "--quiet", "--no-run", *itertools.takewhile("--".__ne__, args)])
                         for _, args in RUST_TESTS if "--test" not in args)
    compiling = subprocess.Popen(["nice", "-n", "19", "sh", "-c", script], cwd=j.ROOT,
                                 stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        yield
    finally:
        compiling.wait()  # cargo holds a lock on target/, so a later stage would wait anyway


def eunit(modules):
    """Fresh nodes at once, one per core, as `just test-runtime` runs the whole suite (BT-6084)."""
    names = ",".join(modules)
    if j.IS_WINDOWS:  # the escript does not run there
        return j.run(["rebar3", "eunit", "--cover=false", "--module=" + names], cwd=j.RUNTIME)
    os.chdir(j.RUNTIME)
    # `build` has made the binary. Without this the pre-hook runs `cargo build`, which waits
    # for the lock that `rust_tests_compiling` holds until all of it is compiled.
    env = {**os.environ, "BEAMTALK_RUN_ONLY": "1"}
    try:
        return j.eunit_node_groups(env, "--only", names)
    finally:
        os.chdir(j.ROOT)


def bunit(tests, fixtures, root=j.ROOT):
    run_dir = root / BUNIT_RUN_DIR
    shutil.rmtree(run_dir, ignore_errors=True)
    try:
        (run_dir / "fixtures").mkdir(parents=True)
        for path in tests:
            shutil.copy(root / path, run_dir)
        for path in fixtures:
            target = run_dir / "fixtures" / Path(path).relative_to("stdlib/test/fixtures")
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(root / path, target)
        return j.run([str(debug_dir() / f"beamtalk{j.EXE}"), "test", "--warnings-as-errors", "--quiet",
                      run_dir.relative_to(root / "stdlib").as_posix()],
                     cwd=root / "stdlib", env=j.beamtalk_env())
    finally:
        shutil.rmtree(run_dir, ignore_errors=True)


def main(argv=None):
    """Every stage after the build runs, so one run names every failure."""
    j.utf8_stdio()
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--epmd-port", required=True)
    args = parser.parse_args(argv)
    os.environ.update({"BEAMTALK_NO_FILE_LOG": "1", "BEAMTALK_NO_FOREGROUND_PRUNE": "1"})
    os.environ["ERL_EPMD_PORT"] = os.environ.get("ERL_EPMD_PORT") or args.epmd_port
    modules, tests, fixtures = selection()
    if not modules or not tests:
        j.out("❌ [gate.os_dependent] matches no EUnit module or no BUnit file")
        return 1
    failed = []

    def stage(name, rc_of):
        j.out(f"── {name} ──")
        start = time.monotonic()
        rc = rc_of()
        j.out(f"── {name}: {'ok' if rc == 0 else f'FAILED (exit {rc})'} in {time.monotonic() - start:.0f}s ──")
        if rc != 0:
            failed.append(name)

    stage("build", build)
    if not failed:
        with rust_tests_compiling():
            stage(f"EUnit ({len(modules)} modules)", lambda: eunit(modules))
        stage(f"BUnit ({len(tests)} files)", lambda: bunit(tests, fixtures))
        for crate, args in RUST_TESTS:
            stage(f"cargo test of {crate}", lambda args=args: j.run(
                ["cargo", "test", "--quiet", *args], cwd=j.ROOT))
    if failed:
        j.out(f"❌ failed: {', '.join(failed)}")
        return 1
    j.out("✅ OS-dependent tests complete")
    return 0


if __name__ == "__main__":
    sys.exit(main())
