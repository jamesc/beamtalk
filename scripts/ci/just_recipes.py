# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The bodies of the Justfile recipes that were bash + PowerShell twins (BT-6048).

Each recipe used to be a bash body plus a hand-written PowerShell twin. They live
here once, so one file is read on every platform and the two cannot drift
unnoticed. The Justfile keeps a one-line dispatch:

    python scripts/ci/just_recipes.py <command> [args...]

Commands: runtime, runtime-paths, rust,
check-path-modules, linux-only, unix-only, stamp, git-bash, rm-rf, clean-rust,
purge-cargo-cache, erlang-compile, hex-bridge, build-vscode, test-desktop,
dist-desktop-platform, dist-liveview, liveview-agent-files, dist-vscode-platform, install, dist.

Also `coverage-live-suites` (BT-7237): the `--ignored` pass of `just coverage-rust*`, in lanes.

Also `slow-cli` (BT-6049): checks the slow `beamtalk-cli` tier's test names against the archive.

And the build-once recipes (BT-6089, ADR 0159 step B): `pack-build` and `unpack-build`
(the artifacts), and the run-only forms of the test recipes (`run-lang`, `run-examples`,
`run-archived`, `run-rust`, `run-hermetic-home`, `doctests`, `slow-cli`,
`runtime --run-only`). A run-only form tests the build that
is already in the tree and never builds one.

Each recipe behaves the same on every platform. Where the old Unix and Windows
bodies had drifted, one side was chosen (see "Behaviour changes" in the BT-6048
pull requests).
"""

import argparse
import concurrent.futures
import contextlib
import json
import os
import re
import select
import shlex
import shutil
import signal
import socket
import stat
import subprocess
import sys
import tarfile
import tempfile
import time
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNTIME = ROOT / "runtime"
IS_WINDOWS = os.name == "nt"


def release_binaries():
    """The binaries a release ships, from scripts/ci/release-binaries.txt (BT-6334)."""
    lines = (ROOT / "scripts/ci/release-binaries.txt").read_text().splitlines()
    return [l.strip() for l in lines if l.strip() and not l.lstrip().startswith("#")]


RELEASE_BINARIES = BUNDLE_BINS = release_binaries()

# Empty values are passed as `--name=` (one non-empty token): Windows PowerShell 5.1
# drops a bare empty-string argument to a native command.

# Lines `cargo test` output is reduced to on success (grep -E / Select-String).
CARGO_SUMMARY = re.compile(r"^test result:|FAILED|^error")

# The EUnit path-sensitive module convention (BT-6048, BT-5727): a test module
# under runtime/apps/*/test opts in with `-beamtalk_path_sensitive(true).` and is
# then run by `test-runtime-paths` on every platform. `false` opts a module out
# even though its name looks path-sensitive; the check below insists on one of
# the two for every module whose name matches NAME_RE.
PATH_ATTR = re.compile(r"^-beamtalk_path_sensitive\((true|false)\)\.", re.MULTILINE)
NAME_RE = re.compile(r"(^|_)(paths?|git|staging)(_|$)|workspace_file")


def out(text=""):
    sys.stdout.write(text + "\n")
    sys.stdout.flush()


def resolve(cmd):
    """`cmd` with its program resolved through PATH and PATHEXT.

    On Windows `subprocess` with an argv list only appends `.exe`, so `rebar3`
    installed as `rebar3.cmd` (the usual install) would not be found; the
    PowerShell bodies this replaced resolved it. A program that is not found is
    left as written, so the error names it.
    """
    return [shutil.which(cmd[0]) or cmd[0], *cmd[1:]]


def run(cmd, env=None, cwd=None):
    """Run `cmd` with inherited stdio; return its exit code."""
    return subprocess.call(resolve(cmd), env=env, cwd=cwd)


def capture(cmd, env=None, cwd=None):
    """Run `cmd`, stderr merged into stdout; return (exit code, output text)."""
    proc = subprocess.run(
        resolve(cmd),
        env=env,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        encoding="utf-8",
        errors="replace",
    )
    return proc.returncode, proc.stdout


def utf8_stdio():
    """Print UTF-8 whatever the console's code page is (cp1252 on a Windows runner)."""
    for stream in (sys.stdout, sys.stderr):
        if hasattr(stream, "reconfigure"):
            stream.reconfigure(encoding="utf-8", errors="replace")


def have(program):
    return shutil.which(program) is not None


# ── test-runtime ───────────────────────────────────────────────────────────────


def eunit_summary(label, text):
    """Pipe `text` through eunit-failure-summary.sh (names every failed test)."""
    subprocess.run(
        resolve(["bash", str(ROOT / "scripts/ci/eunit-failure-summary.sh"), label]),
        input=text,
        encoding="utf-8",
        errors="replace",
    )


def eunit(label, args, env):
    """One `rebar3 eunit` half, the same on every platform (BT-6048).

    With BEAMTALK_EUNIT_PROGRESS set, each line is printed as it arrives and kept
    for the failure summary: a run cancelled at its timeout still shows how far it
    got, and beamtalk_eunit_progress names a stuck test (BT-4775, BT-5865). Without
    it the run is buffered; the last two lines are printed on success and everything
    on failure. On failure the summary names every failed test and rebar3's own exit
    code is returned.
    """
    cmd = resolve(["rebar3", "eunit", "--cover=false", *args])
    if env.get("BEAMTALK_EUNIT_PROGRESS") not in (None, "", "0"):
        proc = subprocess.Popen(cmd, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                encoding="utf-8", errors="replace")
        lines = []
        for line in proc.stdout:
            line = line.rstrip("\r\n")
            lines.append(line)
            out(line)
        rc = proc.wait()
        text = "\n".join(lines)
    else:
        rc, text = capture(cmd, env=env)
        text = text.rstrip("\n")
        if rc == 0:
            out("\n".join(text.split("\n")[-2:]))
        else:
            out(text)
    if rc != 0:
        eunit_summary(label, text + "\n")
    return rc


def eunit_one_node(env, *, both=False):
    """The suite as `rebar3 eunit` runs it: one node, then a second one for the stdlib suites.

    The stdlib half runs only if the first one passes, or always with `both`.
    """
    failed = 0
    for label, extra in (("EUnit runtime+workspace+compiler", []),
                         ("EUnit stdlib", ["--dir=apps/beamtalk_stdlib/test"])):
        rc = eunit(label, extra, env)
        failed = failed or rc
        if rc != 0 and not both:
            break
    return failed


def eunit_node_groups(env, *extra):
    """The same modules as one fresh node per core, all at once (ADR 0159 decision 3, BT-6084).

    In CI the output is streamed, so a cancelled job shows how far it got; locally a pass
    prints only the totals. The XML reports go to BEAMTALK_EUNIT_SUREFIRE_DIR as in a
    `rebar3 eunit` run; that variable is kept from the escript, whose own `rebar3` start
    (it compiles the test build) would write a report there too.
    """
    env = dict(env)
    surefire = env.pop("BEAMTALK_EUNIT_SUREFIRE_DIR", None)
    reports = RUNTIME / "_build" / "isolation"
    for old in reports.glob("group_*"):  # of a run with more groups
        shutil.rmtree(old)
    (reports / "groups-summary.md").unlink(missing_ok=True)
    cmd = ["escript", str(ROOT / "scripts/ci/eunit-isolation.escript"), "groups", *extra]
    if env.get("GITHUB_ACTIONS"):
        rc = run(cmd, env=env)
    else:
        rc, text = capture(cmd, env=env)
        lines = text.rstrip("\n").split("\n")
        out("\n".join(lines[-3:] if rc == 0 else lines))
    if surefire:
        for report in reports.glob("group_*/TEST-*.xml"):
            shutil.copy(report, surefire)
    return rc


def cmd_runtime(args):
    """`test-runtime`: the whole EUnit suite; run from `runtime/` (the recipe's working dir).

    Node groups on every platform. One node with `--one-node` (`test-runtime-one-node`, which
    the nightly runs on Linux). To put `just test-runtime` back on one node, make `one_node`
    below always true.

    `--run-only` (`run-test-runtime`, BT-6089) tests the build in the tree: it checks the
    build is there and sets BEAMTALK_RUN_ONLY=1, which the `rebar3 eunit` pre-hook
    (test_fixtures/compile_fixtures.escript) reads to skip its `cargo build`. `rebar3 eunit`
    itself still compiles the test profile (`_build/test`); the default profile is taken as given.
    """
    env = {**os.environ, "BEAMTALK_NO_FILE_LOG": "1", "BEAMTALK_NO_FOREGROUND_PRUNE": "1"}
    if args.run_only:
        if not require_build("run-test-runtime-one-node" if args.one_node else "run-test-runtime"):
            return 1
        env["BEAMTALK_RUN_ONLY"] = "1"
    env["ERL_EPMD_PORT"] = os.environ.get("ERL_EPMD_PORT") or args.epmd_port
    out("🧪 Running Erlang runtime unit tests...")
    one_node = args.one_node
    if args.check_groups:
        reference = RUNTIME / "_build" / "isolation" / "reference"
        shutil.rmtree(reference, ignore_errors=True)
        reference.mkdir(parents=True)
        start = time.monotonic()
        # Both halves, also after a failure: the case check needs every report.
        rc = eunit_one_node({**env, "BEAMTALK_EUNIT_SUREFIRE_DIR": str(reference)}, both=True)
        out(f"one node: {time.monotonic() - start:.0f}s, exit {rc}")
        # rebar3 names the report of `--dir` after the path, with `:` for `/`. An artifact with
        # such a file is refused as a whole (BT-7468).
        for report in reference.iterdir():
            report.rename(report.with_name(re.sub(r'[":<>|*?\r\n]', "_", report.name)))
        rc = eunit_node_groups(env, "--check-cases", str(reference)) or rc
    else:
        rc = eunit_one_node(env) if one_node else eunit_node_groups(env)
    if rc == 0:
        out("✅ Runtime tests complete")
    return rc


def cmd_isolation(args):
    """`run-test-isolation` (BT-6158): `eunit-isolation.escript` over the build in the tree.

    The run-only form of `test-isolation`: it checks the build is there and sets
    BEAMTALK_RUN_ONLY=1 (the `rebar3 eunit` pre-hook skips its `cargo build`, as in `cmd_runtime`);
    the escript's own preparation still compiles the test profile. Run from `runtime/`.
    """
    if not require_build("run-test-isolation"):
        return 1
    env = {**os.environ, "BEAMTALK_RUN_ONLY": "1"}
    env["ERL_EPMD_PORT"] = os.environ.get("ERL_EPMD_PORT") or args.epmd_port
    return run(["escript", "../scripts/ci/eunit-isolation.escript", *args.isolation_args], env=env)


# ── test-runtime-paths ─────────────────────────────────────────────────────────


def test_dirs():
    return sorted(RUNTIME.glob("apps/*/test"))


def path_modules():
    """(selected, unmarked): modules marked `true`, and name-matching modules with no mark."""
    selected, unmarked = [], []
    for d in test_dirs():
        for f in sorted(d.glob("*.erl")):
            mark = PATH_ATTR.search(f.read_text(encoding="utf-8"))
            if mark and mark.group(1) == "true":
                selected.append(f.stem)
            elif not mark and NAME_RE.search(f.stem):
                unmarked.append(f.relative_to(ROOT).as_posix())
    return sorted(selected), unmarked


def cmd_check_path_modules(_args):
    selected, unmarked = path_modules()
    if unmarked:
        out("❌ test modules whose name looks path-sensitive carry no")
        out("   -beamtalk_path_sensitive(true | false). attribute, so `just test-runtime-paths`")
        out("   neither runs them nor was told to leave them out:")
        for f in unmarked:
            out(f"   {f}")
        out("   Add `-beamtalk_path_sensitive(true).` (runs on macOS and Windows too) or")
        out("   `-beamtalk_path_sensitive(false).` with a comment saying why not.")
        return 1
    if not selected:
        out("❌ no test module is marked -beamtalk_path_sensitive(true).")
        return 1
    out(f"✅ {len(selected)} path-sensitive EUnit modules, all run by test-runtime-paths")
    return 0


def cmd_runtime_paths(_args):
    """`test-runtime-paths`: run from `runtime/`."""
    selected, _ = path_modules()
    if not selected:
        out("❌ no test module is marked -beamtalk_path_sensitive(true).")
        return 1
    env = {**os.environ, "BEAMTALK_NO_FILE_LOG": "1", "BEAMTALK_NO_FOREGROUND_PRUNE": "1"}
    return run(["rebar3", "eunit", "--cover=false", "--module=" + ",".join(selected)], env=env)


# ── nextest / cargo recipes ────────────────────────────────────────────────────

NEXTEST = ["--lib", "--bins", "--tests", "--examples", "--no-fail-fast",
           "--status-level", "fail", "--final-status-level", "fail"]


def cmd_slow_cli(args):
    """`run-check-slow-cli-tier` (BT-6049, BT-6089): check the slow `beamtalk-cli` tier names.

    Fails if a name in `slow_cli_test_names` matches no test in the archive: the fast tier
    excludes the filterset by name, so a rename would otherwise quietly move the test back
    to the fast tier (or a deletion leave a stale name behind). Lists the archive's tests;
    never builds. (The tier itself runs through `run-rust`.)
    """
    out("🐢 Checking the slow beamtalk-cli tier names match tests...")
    if not have("cargo-nextest"):
        out("cargo-nextest not found: the slow CLI tier already ran inside "
            "test-rust's cargo test fallback (no tiering without nextest)")
        out("✅ Slow beamtalk-cli tier complete")
        return 0
    if not (require_build("run-check-slow-cli-tier", beam=False)
            and require_archive("run-check-slow-cli-tier", args.archive)):
        return 1
    # stdout is the JSON listing; build output stays on stderr.
    with extracted(args.archive) as target:
        proc = subprocess.run(
            resolve(["cargo", "nextest", "list", *target, "--message-format", "json",
                     "-E", args.filterset]),
            stdout=subprocess.PIPE, encoding="utf-8", errors="replace")
    if proc.returncode != 0:
        return proc.returncode
    listed = set()
    for suite in json.loads(proc.stdout).get("rust-suites", {}).values():
        for name, case in suite.get("testcases", {}).items():
            if case.get("filter-match", {}).get("status") == "matches":
                listed.add(name)
    missing = [n for n in args.names.split() if n not in listed]
    if missing:
        out("❌ slow_cli_test_names (Justfile) lists tests that do not exist; a renamed test "
            "has silently moved back to the fast tier:")
        for n in missing:
            out(f"   {n}")
        return 1
    out(f"✅ All {len(args.names.split())} slow-tier names match a test")
    return 0

def cargo_summary(cmd):
    """Run `cmd`; print only the summary lines, or everything on failure. Return the code."""
    rc, text = capture(cmd)
    for line in text.split("\n"):
        if CARGO_SUMMARY.search(line.rstrip("\r")):
            out(line.rstrip("\r"))
    if rc != 0:
        sys.stdout.write(text)
        sys.stdout.flush()
    return rc


def lib_package_kinds(crate):
    """The target kinds of workspace package `crate`, or None when there is no such package."""
    rc, text = capture(["cargo", "metadata", "--no-deps", "--format-version", "1"])
    if rc != 0:
        sys.stdout.write(text)
        sys.exit(rc)
    for pkg in json.loads(text)["packages"]:
        if pkg["name"] == crate:
            return [k for t in pkg["targets"] for k in t["kind"]]
    return None


def cmd_rust(args):
    """`_test-rust`: the fast Rust tier for CRATE (or the workspace) under FILTERSET."""
    part = args.partition
    shard = f", shard {part}" if part else ""
    out(f"🧪 Running Rust tests (fast{shard})...")
    nextest = have("cargo-nextest")
    lib, doc, pkg, partition_args = ["--lib"], True, [], []
    if part:
        if not nextest:
            out(f"❌ a test partition ({part}) needs cargo-nextest")
            return 1
        partition_args = ["--partition", part]
        # nextest cannot partition the doctests: shard 1 runs them all.
        doc = bool(re.match(r"^[a-z]+:1/", part))
    if args.crate:
        pkg = ["-p", args.crate]
        kinds = lib_package_kinds(args.crate)
        if kinds is None:
            out(f"❌ no workspace package named {args.crate}")
            return 1
        if not any(re.search(args.lib_kinds, k) for k in kinds):
            lib, doc = [], False
    skip = shlex.split(args.skip_cargo_args)
    if nextest:
        rc = run(["cargo", "nextest", "run", *lib, *NEXTEST[1:], "-E", args.filterset,
                  *partition_args, *pkg])
        if rc != 0:
            return rc
        fallback = None
    else:
        out("cargo-nextest not found; falling back to cargo test (serial per binary, "
            "slower; runs the corpus tier and the bench smoke too)")
        fallback = ["--all-targets", *skip, "--quiet", *pkg]
    passes = ([fallback] if fallback else []) + ([["--doc", "--quiet", *pkg]] if doc else [])
    for extra in passes:
        rc = cargo_summary(["cargo", "test", *extra])
        if rc != 0:
            return rc
    out("✅ Rust tests complete")
    return 0


# ── build once, run only (BT-6089, ADR 0159 step B) ────────────────────────────
#
# `pack-build DIR` turns a finished `just build` into three artifacts in DIR and
# `unpack-build DIR` puts `bins` and `beam` back into a checkout:
#   rust-tests.tar.zst  the nextest archive (nextest extracts it itself, when it runs)
#   bins.tar            the shipped binaries from a plain `cargo build --bins`, in target/debug
#   beam.tar            runtime/_build, the stdlib ebin and runtime/.rebar3-compile.lock
# The tars are tars so that symlinks (runtime/_build has relative ones) and file modes survive
# an upload. `bins` is not part of the nextest archive on purpose: the archive's binaries are
# built with the dev-dependency `test` features on, which `beamtalk test` must not run under
# (BT-4749); `cargo build --bins` builds without them.
#
# A run-only recipe (`run-test-*`) tests the build already in the tree. It fails, naming what
# is missing, when there is none; it never calls cargo build, build-stdlib or `rebar3 compile`.

EXE = ".exe" if IS_WINDOWS else ""
BINS_TAR, BEAM_TAR, RUST_ARCHIVE = "bins.tar", "beam.tar", "rust-tests.tar.zst"
BEAM_PATHS = ["runtime/_build", "runtime/apps/beamtalk_stdlib/ebin", "runtime/.rebar3-compile.lock"]
# Written into `bins`: the workspace path the build was made at. Tests find binaries through
# paths baked in at compile time (`env!("CARGO_BIN_EXE_...")`), so a build only runs at that path.
WORKSPACE_MARK = "target/debug/.beamtalk-build-workspace"
# Written by `pack-rust-tests` and archived (.config/nextest.toml): the version the archive's
# test binaries carry (BT-6937).
ARCHIVE_VERSION_MARK = "target/debug/.beamtalk-archive-version"
RUNTIME_APP = "runtime/_build/default/lib/beamtalk_workspace/ebin/beamtalk_workspace.app"
# The run-only recipes whose archived test binaries talk to a workspace node, which refuses
# a client of another version. (The run-archived suites all do.)
NODE_RECIPES = {"run-test-rust", "run-test-rust-shard", "run-test-cli-slow"}


# The shipped binaries, kept apart from target/debug (BT-4749). A `cargo build --all-targets`
# puts the dev-dependency test features back into target/debug/beamtalk, and a `beamtalk`
# suite must keep testing the binary that ships. So the plain binaries are copied here when
# `bins` is built or unpacked, and the suites that run `beamtalk` use this copy.
# It sits at the same depth as target/debug, and BEAMTALK_RUNTIME_DIR names the runtime it
# cannot find from its own path.
def plain_dir():
    return ROOT / "target" / "plain" / "debug"


def cargo_target_dir():
    """Where cargo builds: `CARGO_TARGET_DIR` (relative to the checkout), else `target`."""
    return ROOT / (os.environ.get("CARGO_TARGET_DIR") or "target")


def install_plain_bins(debug):
    """Copy the plain binaries from the debug directory DEBUG to `plain_dir()`.

    Each file is replaced, never written into: `just ci` runs `lint` (which reaches this
    through `coverage-build`) beside the suites executing the old copy, and writing into a
    running binary fails with ETXTBSY. A running process keeps the old file.
    """
    plain_dir().mkdir(parents=True, exist_ok=True)
    for b in BUNDLE_BINS:
        name = f"{b}{EXE}"
        staged = plain_dir() / f".{name}.{os.getpid()}.tmp"
        shutil.copy2(debug / name, staged)
        os.replace(staged, plain_dir() / name)


def beamtalk_exe():
    return plain_dir() / f"beamtalk{EXE}"


def beamtalk_env():
    return {**os.environ, "BEAMTALK_RUNTIME_DIR": str(RUNTIME)}


def cmd_build_bins(_args):
    """`build-bins`: the shipped binaries, plain (no dev-dependency test features), and their copy."""
    rc = run(["cargo", "build", "--bins", "--quiet"])
    if rc == 0:
        install_plain_bins(cargo_target_dir() / "debug")
    return rc


# The run-only recipes that run `beamtalk` itself: they need the plain copy.
PLAIN_RECIPES = {f"run-test-{n}" for n in ("stdlib", "bunit", "metamorphic", "learn", "stdlib-docs", "examples", "example-docs")} | {"run-build-examples"}


def require_build(recipe, bins=True, beam=True):
    """True when the build a run-only recipe tests is in the tree; else say what is missing."""
    missing = []
    if bins:
        missing += [f"target/debug/{b}{EXE}" for b in ("beamtalk", "beamtalk-compiler-port")
                    if not (ROOT / "target" / "debug" / f"{b}{EXE}").is_file()]
    if beam:
        if not any((ROOT / "runtime/apps/beamtalk_stdlib/ebin").glob("*.beam")):
            missing.append("runtime/apps/beamtalk_stdlib/ebin/*.beam")
        if not (ROOT / "runtime/_build/default").is_dir():
            missing.append("runtime/_build/default")
    if bins and recipe in PLAIN_RECIPES and not beamtalk_exe().is_file():
        missing.append(f"target/plain/debug/beamtalk{EXE} (the plain binary: `just build-bins` or `just unpack-build`)")
    if not missing:
        return True
    out(f"❌ {recipe}: no build to test (missing: {', '.join(missing)}).")
    out("   A run-only recipe tests a build that is already there and never builds one. "
        "Run `just build` and `just build-bins`, or `just unpack-build DIR` on the artifacts "
        "`just pack-build DIR` made.")
    return False


def require_archive(recipe, archive):
    if Path(archive).is_file():
        return True
    out(f"❌ {recipe}: the nextest archive {archive} does not exist. A run-only recipe never "
        "builds: `just pack-rust-tests` makes it (`just pack-build DIR` does, with the other artifacts).")
    return False


def tar_pack(path, members):
    with tarfile.open(path, "w") as tar:
        for m in members:
            tar.add(ROOT / m, arcname=m)  # symlinks stay symlinks (dereference is off)


def cmd_pack_rust_tests(args):
    """`pack-rust-tests`: the nextest archive of every test binary (builds them)."""
    archive = Path(args.archive)
    archive.parent.mkdir(parents=True, exist_ok=True)
    out(f"📦 Packing the nextest archive {archive}...")
    # The rule rebar3 stamps the runtime's `.app` files with, so the two compare exactly.
    rc, version = capture(["escript", "scripts/version.escript"], cwd=ROOT)
    if rc != 0:
        out(version)
        return rc
    # nextest reads it relative to cargo's target directory.
    mark = cargo_target_dir() / Path(ARCHIVE_VERSION_MARK).relative_to("target")
    mark.parent.mkdir(parents=True, exist_ok=True)
    mark.write_text(version.strip(), encoding="utf-8")
    return run(["cargo", "nextest", "archive", "--lib", "--bins", "--tests", "--examples",
                "--archive-file", str(archive)])


def cmd_pack_build(args):
    """`pack-build DIR`: the three artifacts, from a finished `just build`."""
    if not require_build("pack-build"):
        return 1
    d = Path(args.dir)
    d.mkdir(parents=True, exist_ok=True)
    rc = cmd_pack_rust_tests(argparse.Namespace(archive=str(d / RUST_ARCHIVE)))
    # After the archive: its build leaves the binaries with the test features on, and
    # `bins` must hold the ones that ship.
    return rc or cmd_pack_plain(args)


def cmd_pack_plain(args):
    """`pack-plain DIR`: `bins` and `beam`, from a finished `just build` or `just build-plain`."""
    if not require_build("pack-plain"):
        return 1
    d = Path(args.dir)
    d.mkdir(parents=True, exist_ok=True)
    out("📦 Packing bins (a plain `cargo build --bins`) and beam...")
    rc = cmd_build_bins(None)
    if rc != 0:
        return rc
    mark = ROOT / WORKSPACE_MARK
    mark.write_text(str(ROOT), encoding="utf-8")
    share = ["target/share"] if (ROOT / "target/share").is_dir() else []
    tar_pack(d / BINS_TAR, [f"target/debug/{b}{EXE}" for b in BUNDLE_BINS] + [WORKSPACE_MARK] + share)
    tar_pack(d / BEAM_TAR, BEAM_PATHS)
    for name in (BINS_TAR, BEAM_TAR):
        out(f"   {name}: {(d / name).stat().st_size / 1e6:.0f} MB")
    out(f"✅ Build packed into {d}")
    return 0


def tar_unpack(path):
    with tarfile.open(path) as tar:
        for m in tar.getmembers():
            top = ROOT / m.name
            if top.is_symlink() or top.is_file():
                top.unlink()
        kw = {"filter": "tar"} if hasattr(tarfile, "tar_filter") else {}
        tar.extractall(ROOT, **kw)


def cmd_unpack_build(args):
    """`unpack-build DIR`: `bins` and `beam` into this checkout, which must be at the build's path."""
    d = Path(args.dir)
    for name in (BINS_TAR, BEAM_TAR):
        if not (d / name).is_file():
            out(f"❌ unpack-build: {d / name} does not exist")
            return 1
    with tarfile.open(d / BINS_TAR) as tar:
        recorded = tar.extractfile(WORKSPACE_MARK).read().decode("utf-8")
    if Path(recorded) != ROOT:
        out(f"❌ unpack-build: the build was made at {recorded} but this checkout is {ROOT}. "
            "The test binaries have that path baked in (env!(\"CARGO_BIN_EXE_...\")); "
            "check the build out at the same path.")
        return 1
    # beam first, as the run-only recipes check bins last.
    shutil.rmtree(ROOT / "runtime/_build", ignore_errors=True)
    tar_unpack(d / BEAM_TAR)
    tar_unpack(d / BINS_TAR)
    install_plain_bins(ROOT / "target" / "debug")  # where the tar puts them
    out(f"✅ Unpacked bins and beam from {d}")
    return 0


# ── run-only forms ─────────────────────────────────────────────────────────────


@contextlib.contextmanager
def extracted(archive):
    """The flags that make a nextest `list` or `run` use the tests of ARCHIVE, extracted privately.

    Not over the checkout: extracting over target/debug would replace the shipped binaries
    (`bins`) with the archive's, which carry the test features (BT-4749), and `just ci` runs
    groups side by side that exec them (a write to a running binary fails with ETXTBSY). The
    workspace stays at the same path, so the `env!("CARGO_BIN_EXE_...")` and
    `CARGO_MANIFEST_DIR` paths baked into the test binaries name the tree's own `bins`.

    The archive holds `beamtalk` and a few more binaries but not `beamtalk-compiler-port`, and
    the tests (and the `beamtalk` they spawn) find their helper binaries next to themselves, so
    the shipped five are linked into the extracted `target/debug`, replacing the archive's.
    nextest then runs from the extracted metadata, which keeps the links (a second extraction
    would write through them).
    """
    (ROOT / "target").mkdir(exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="nextest-", dir=ROOT / "target") as into:
        proc = subprocess.run(
            resolve(["cargo", "nextest", "list", "--archive-file", str(archive), "--extract-to", into,
                     "--workspace-remap", str(ROOT), "--list-type", "binaries-only"]),
            stdout=subprocess.DEVNULL)
        if proc.returncode != 0:
            sys.exit(proc.returncode)
        debug = Path(into) / "target" / "debug"
        for b in BUNDLE_BINS:
            link = debug / f"{b}{EXE}"
            if link.is_symlink() or link.exists():
                link.unlink()
            os.symlink(ROOT / "target" / "debug" / f"{b}{EXE}", link)
        meta = Path(into) / "target" / "nextest"
        yield ["--binaries-metadata", str(meta / "binaries-metadata.json"),
               "--cargo-metadata", str(meta / "cargo-metadata.json"),
               "--target-dir-remap", str(Path(into) / "target"), "--workspace-remap", str(ROOT)]


def target_remap(archive_args):
    """The private target directory `extracted` unpacked the archive into."""
    return Path(archive_args[archive_args.index("--target-dir-remap") + 1])


def archive_matches_runtime(recipe, archive_args):
    """True when the archived test binaries and the runtime build carry one version (BT-6937).

    A run-only recipe builds nothing, so after a commit and a `just build` the runtime is new
    and the archive old: the node would refuse the tests' own client, and `just build` cannot
    fix that. Say so before running anything.
    """
    mark = target_remap(archive_args) / "debug" / Path(ARCHIVE_VERSION_MARK).name
    packed = mark.read_text(encoding="utf-8").strip() if mark.is_file() else None
    built = app_version(ROOT / RUNTIME_APP)
    if packed is not None and packed == built:
        return True
    out(f"❌ {recipe}: the nextest archive (beamtalk {packed or 'unrecorded'}) and the runtime "
        f"build (beamtalk {built or 'unrecorded'}) are not from the same commit.")
    plain = recipe.removeprefix("run-") + (" N" if recipe == "run-test-rust-shard" else "")
    out("   Run `just build` and `just pack-rust-tests`, then this recipe again "
        f"(`just {plain}` does both).")
    return False


NEXTEST_RUN = ["--no-fail-fast", "--status-level", "fail", "--final-status-level", "fail"]


def cmd_run_rust(args):
    """`run-test-rust*`, `run-test-corpus`, `run-test-fixture-readers`: nextest from the archive."""
    if not (require_build(args.recipe) and require_archive(args.recipe, args.archive)):
        return 1
    if not have("cargo-nextest"):
        out(f"❌ {args.recipe}: needs cargo-nextest")
        return 1
    out(f"{args.title}...")
    with extracted(args.archive) as archive_args:
        if args.recipe in NODE_RECIPES and not archive_matches_runtime(args.recipe, archive_args):
            return 1
        cmd = ["cargo", "nextest", "run", *archive_args, *NEXTEST_RUN, "-E", args.filterset]
        if args.partition:
            cmd += ["--partition", args.partition]
        rc = run(cmd)
        keep_nextest_reports(archive_args)
    if rc == 0:
        out(f"✅ {args.done}")
    return rc


def keep_nextest_reports(archive_args):
    """Copy nextest's per-profile reports (JUnit) out of the private extraction into target/nextest.

    nextest writes them under the target directory it was given, which is the temporary one
    `extracted` removes; the "Slowest tests" step of CI reads `target/nextest/<profile>/junit.xml`.
    """
    src = target_remap(archive_args) / "nextest"
    for report in sorted(src.glob("*/junit.xml")) if src.is_dir() else []:
        dest = ROOT / "target" / "nextest" / report.parent.name
        dest.mkdir(parents=True, exist_ok=True)
        shutil.copy2(report, dest / report.name)


def archived_suites(archive_args):
    """{binary id: {path, cwd, package}} of the test binaries in the nextest archive (from `extracted`).

    Read from the archive's metadata (`--list-type binaries-only`), never by running the
    binaries: a full `nextest list` executes every test binary with `--list` and has no
    deadline, so one stuck binary used up a whole job without a name (BT-6161). The package
    name and directory come from the cargo metadata the archive carries.
    """
    proc = subprocess.run(
        resolve(["cargo", "nextest", "list", *archive_args, "--list-type", "binaries-only",
                 "--message-format", "json"]),
        stdout=subprocess.PIPE, encoding="utf-8", errors="replace")
    if proc.returncode != 0:
        sys.exit(proc.returncode)
    meta = json.loads(Path(archive_args[archive_args.index("--cargo-metadata") + 1]).read_text(encoding="utf-8"))
    root = Path(meta["workspace_root"])
    # `binaries-only` leaves binary-path where the archive was built; the binaries are in the
    # extraction (`--target-dir-remap`), which a full list used to resolve.
    built_target = Path(meta["target_directory"])
    extracted_target = target_remap(archive_args)
    packages = {p["id"]: p for p in meta["packages"]}
    suites = {}
    for bid, b in json.loads(proc.stdout).get("rust-binaries", {}).items():
        pkg = packages[b["package-id"]]
        manifest_dir = Path(pkg["manifest_path"]).parent
        try:  # the archive may have been built at another path; the workspace is at ROOT here
            manifest_dir = ROOT / manifest_dir.relative_to(root)
        except ValueError:
            pass
        path = Path(b["binary-path"])
        try:
            path = extracted_target / path.relative_to(built_target)
        except ValueError:
            pass
        suites[bid] = {"path": str(path), "cwd": str(manifest_dir), "package": pkg["name"]}
    return suites


def run_archived_binary(suite, libtest_args, summary, env=None):
    """Run one archived test binary directly, as `cargo test` would, in its package directory."""
    env = {**(env or os.environ), "CARGO_MANIFEST_DIR": suite["cwd"]}
    cmd = [suite["path"], *libtest_args]
    if summary:
        rc, text = capture(cmd, env=env, cwd=suite["cwd"])
        for line in text.split("\n"):
            if CARGO_SUMMARY.search(line.rstrip("\r")):
                out(line.rstrip("\r"))
        if rc != 0:
            sys.stdout.write(text)
            sys.stdout.flush()
        return rc
    return run(cmd, env=env, cwd=suite["cwd"])


# What each run-only integration suite runs: the binary ids of the archive, the libtest
# flags the `cargo test` it replaces passed, and whether its output is reduced to the summary.
ARCHIVED = {
    "repl-protocol": ("REPL protocol tests (slow - ~50s)", "REPL protocol tests complete",
                      lambda s: [i for i in s if i == "beamtalk-cli::repl_protocol"], ["--ignored"], False),
    "parity": ("parity tests (REPL / MCP / CLI / LSP)", "Parity tests complete",
               lambda s: [i for i in s if i == "beamtalk-parity-tests::parity"],
               ["--ignored", "--test-threads=1"], False),
    "integration": ("workspace integration tests", "Integration tests complete",
                    lambda s: [i for i in s if i == "beamtalk-cli::bin/beamtalk"],
                    ["--ignored", "--test-threads=1"], True),
    "mcp": ("MCP server integration tests", "MCP integration tests complete",
            lambda s: [i for i, v in s.items() if v["package"] == "beamtalk-mcp"],
            ["--ignored", "--test-threads=1"], True),
}


def cmd_run_archived(args):
    """`run-test-repl-protocol`, `-parity`, `-integration`, `-mcp`: the archived test binary, run directly.

    nextest runs each test in its own process, which would boot a workspace per test; these
    suites share one per process and two of them need `--test-threads=1`, so they run the
    binary with the libtest flags `cargo test ... -- --ignored` gave them. Doctests are the
    `build-rust-tests` job's (`doctests`): running a binary does not run them.
    """
    what, done, pick, flags, summary = ARCHIVED[args.suite]
    recipe = f"run-test-{args.suite}"
    if not (require_build(recipe) and require_archive(recipe, args.archive)):
        return 1
    with extracted(args.archive) as archive_args:
        if not archive_matches_runtime(recipe, archive_args):
            return 1
        suites = archived_suites(archive_args)
        ids = pick(suites)
        if not ids:
            out(f"❌ {recipe}: the archive has no test binary for it")
            return 1
        out(f"🧪 Running {what}...")
        for bid in sorted(ids):
            rc = run_archived_binary(suites[bid], flags, summary)
            if rc != 0:
                return rc
    out(f"✅ {done}")
    return 0


# The binaries of the live suites that take minutes; `live_lanes` gives each its own lane.
# Every other binary, a new one included, runs in the last lane.
LIVE_LANES = ("beamtalk-cli::repl_protocol", "beamtalk-cli::cli")


def live_lanes(ids):
    """The binary ids split into lanes: one for each id of LIVE_LANES, then all the others."""
    missing = [i for i in LIVE_LANES if i not in ids]
    if missing:
        sys.exit(f"❌ coverage-live-suites: no test binary {', '.join(missing)}; update LIVE_LANES")
    return [[i] for i in LIVE_LANES] + [sorted(i for i in ids if i not in LIVE_LANES)]


def stream_lines(cmd, prefix, env, cwd, idle=60):
    """Run `cmd` and print its output line by line behind `prefix`; return its exit code.

    libtest prints `test NAME ... ` before the test and the result after it. A line still
    unfinished after `idle` seconds without output is printed too, so a run that is cut off
    names the test it hung in. The run ends with `cmd`, not with the pipe: a node a test left
    behind can hold it open, and write to it. Unix-only (`select` on a pipe), like the recipe.
    """
    proc = subprocess.Popen(resolve(cmd), env=env, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    pending, last_output, drain_until = b"", time.monotonic(), None
    while True:
        # Asked before reading, so what `cmd` wrote before it exited is still read below.
        if drain_until is None and proc.poll() is not None:
            drain_until = time.monotonic() + 5
        chunk = None
        if select.select([proc.stdout], [], [], 0 if drain_until else min(idle, 1))[0]:
            chunk = os.read(proc.stdout.fileno(), 65536)
        if chunk:
            last_output = time.monotonic()
            *lines, pending = (pending + chunk).split(b"\n")
            for line in lines:
                out(f"{prefix} {line.decode('utf-8', 'replace')}")
        if chunk == b"" or (drain_until and (chunk is None or time.monotonic() > drain_until)):
            if pending:
                out(f"{prefix} {pending.decode('utf-8', 'replace')}")
            proc.stdout.close()
            return proc.wait()
        if pending and time.monotonic() - last_output >= idle:
            out(f"{prefix} still running: {pending.decode('utf-8', 'replace')}")
            last_output = time.monotonic()


def cmd_coverage_live_suites(args):
    """The `--ignored` suites of `just coverage-rust*`, which boot workspaces (BT-7237).

    Each binary runs as `cargo test` would run it, one test at a time, because its tests share
    a workspace. The binaries don't share one, so the lanes run side by side, each with an epmd
    of its own (as the groups of `just ci`): node names of one lane never meet another's.
    Every lane runs to its end; its lines carry the lane's number. Needs the environment of
    `cargo llvm-cov show-env`, so that listing the binaries finds them built.
    """
    # The recipe starts this with `&`, and a script's background jobs ignore SIGINT, as do the
    # processes they start: without this, Ctrl-C would leave the suites running.
    signal.signal(signal.SIGINT, signal.SIG_DFL)
    cmd = ["cargo", "nextest", "list", "--workspace", "--lib", "--bins", "--tests",
           "--target-dir", args.target_dir, "--list-type", "binaries-only", "--message-format", "json"]
    proc = subprocess.run(resolve(cmd), stdout=subprocess.PIPE, encoding="utf-8", errors="replace", cwd=ROOT)
    if proc.returncode != 0:
        return proc.returncode
    meta = subprocess.run(resolve(["cargo", "metadata", "--no-deps", "--format-version", "1"]),
                          stdout=subprocess.PIPE, encoding="utf-8", check=True, cwd=ROOT)
    dirs = {p["id"]: str(Path(p["manifest_path"]).parent) for p in json.loads(meta.stdout)["packages"]}
    suites = {bid: {"path": b["binary-path"], "cwd": dirs[b["package-id"]]}
              for bid, b in json.loads(proc.stdout)["rust-binaries"].items()}
    flags = ["--ignored", "--test-threads=1", *args.libtest_args]

    def lane(number, ids):
        prefix = f"[lane {number}]"
        env = {**os.environ, "ERL_EPMD_PORT": str(args.epmd_port + number)}
        start, failed = time.monotonic(), []
        for bid in ids:
            suite = suites[bid]
            out(f"{prefix} Running {bid}")
            if stream_lines([suite["path"], *flags], prefix, cwd=suite["cwd"],
                            env={**env, "CARGO_MANIFEST_DIR": suite["cwd"]}) != 0:
                failed.append(bid)
        out(f"{prefix} done in {time.monotonic() - start:.0f} s")
        return failed

    lanes = live_lanes(suites)
    with concurrent.futures.ThreadPoolExecutor(len(lanes)) as pool:
        failed = [bid for lane_failed in pool.map(lane, range(len(lanes)), lanes) for bid in lane_failed]
    if failed:
        out(f"❌ live suites failed: {', '.join(sorted(failed))}")
    return 1 if failed else 0


def cmd_run_hermetic_home(args):
    """`run-test-hermetic-home` (BT-5035): the beamtalk-cli lib and bin tests, from the archive,
    with HOME at an empty directory; fails if anything was written under it.

    Run by nextest under the `hermetic-home` profile (`.config/nextest.toml`), so a test that
    stalls is terminated and named instead of silently using up the job (BT-6161). nextest
    itself runs with the fake HOME too; it reads and writes nothing there (the check below
    would fail the run if it did).
    """
    if not (require_build("run-test-hermetic-home") and require_archive("run-test-hermetic-home", args.archive)):
        return 1
    if not have("cargo-nextest"):
        out("❌ run-test-hermetic-home: needs cargo-nextest")
        return 1
    with extracted(args.archive) as archive_args:
        suites = archived_suites(archive_args)
        return hermetic_home(suites, archive_args)


# mise's own directories: the variable that names each, the XDG variable it defaults below, and
# that one's default below HOME. `cli_common/mod.rs` has the same table for the Rust tests that
# set a HOME of their own; test_just_recipes.py compares the two.
MISE_DIRS = (
    ("MISE_CONFIG_DIR", "XDG_CONFIG_HOME", ".config"),
    ("MISE_DATA_DIR", "XDG_DATA_HOME", ".local/share"),
    ("MISE_STATE_DIR", "XDG_STATE_HOME", ".local/state"),
    ("MISE_CACHE_DIR", "XDG_CACHE_HOME", "Library/Caches" if sys.platform == "darwin" else ".cache"),
)


def mise_dirs():
    """mise's directories as they are now, for a process that gets another HOME.

    Any tool may be a shim of mise (`cargo`, `erl`, ...). With only HOME changed mise finds
    neither its installs nor its list of trusted files, and takes the real home's config for
    one of a parent folder, which needs trust. Only mise reads these variables, nothing of
    ours does. Empty on Windows, where mise keeps its installs under LOCALAPPDATA.
    """
    if os.name == "nt":
        return {}
    return {var: os.environ.get(var) or str(Path(os.environ.get(xdg) or Path.home() / rel) / "mise")
            for var, xdg, rel in MISE_DIRS}


def hermetic_home(suites, archive_args):
    ids = [i for i, v in suites.items()
           if v["package"] == "beamtalk-cli" and (i == "beamtalk-cli" or i.startswith("beamtalk-cli::bin/"))]
    if not ids:
        out("❌ run-test-hermetic-home: the archive has no beamtalk-cli lib or bin test binary")
        return 1
    filterset = " | ".join(f"binary_id(={i})" for i in sorted(ids))
    # The real `erl`, not mise's shim, which runs only below a folder that sets a version.
    rc, found = capture(["mise", "which", "erl"]) if have("mise") else (1, "")
    erl = found.strip() if rc == 0 and found.strip() else shutil.which("erl")
    path = os.pathsep.join(([str(Path(erl).parent)] if erl else []) + [os.environ.get("PATH", "")])
    with tempfile.TemporaryDirectory() as fake_home:
        env = {**os.environ, **mise_dirs(), "HOME": fake_home, "USERPROFILE": fake_home, "PATH": path,
               "CARGO_HOME": os.environ.get("CARGO_HOME") or str(Path.home() / ".cargo"),
               "RUSTUP_HOME": os.environ.get("RUSTUP_HOME") or str(Path.home() / ".rustup")}
        rc = run(["cargo", "nextest", "run", *archive_args, "--profile", "hermetic-home", *NEXTEST_RUN,
                  "-E", filterset], env=env)
        if rc != 0:
            return rc
        left = [n for n in os.listdir(fake_home) if n in (".beamtalk", ".config")]
        if left:
            out("❌ tests wrote under the fake HOME:")
            for f in sorted(Path(fake_home).rglob("*"))[:20]:
                out(f"   {f}")
            return 1
    out("✅ no test touched HOME")
    return 0


def split_extra(text):
    return shlex.split(text)


# `just test-learn`'s pages: the learning guide, then the published reference pages (BT-6175).
DOC_PAGES = [
    "docs/learning/",
    "docs/beamtalk-language-features.md",
    *sorted(p.relative_to(ROOT).as_posix() for p in ROOT.glob("docs/guide-*.md")),
    "docs/beamtalk-tooling.md",
    "docs/beamtalk-agent-native-development.md",
    "docs/beamtalk-native-erlang.md",
    "docs/beamtalk-syntax-rationale.md",
    "docs/known-limitations.md",
    "docs/beamtalk-packages.md",
    "docs/beamtalk-upgrading.md",
    "README.md",
]

LANG = {
    # name: (subcommand, working directory, trailing fixed args, start, done)
    "stdlib": ("test-stdlib", "stdlib", [], "🧪 Running stdlib tests...", "✅ Stdlib tests complete"),
    "bunit": ("test", "stdlib", [], "🧪 Running BUnit tests...", "✅ BUnit tests complete"),
    "metamorphic": ("test-metamorphic", "stdlib", [], "🧬 Running metamorphic tests...",
                    "✅ Metamorphic tests complete"),
    # BT-6175: the learning guide plus every published page with Beamtalk blocks; an unmarked
    # block is run, a `<!-- btskip: reason -->` one is counted against the skip budget.
    "learn": ("test-docs", ".", [*DOC_PAGES, "--skip-budget", "scripts/ci/doc-skip-budget.txt", "--full-budget"],
              "📚 Running learning guide and reference page doctests...",
              "✅ Learning guide and reference page tests complete"),
    # BT-6176: every `///` example with a `// =>` in stdlib/src, same marker and display as `learn`;
    # the receivers they need come from stdlib/doc-fixtures.
    "stdlib-docs": ("test-docs", ".", ["--doc-comments", "--fixtures", "stdlib/doc-fixtures",
                                       "--skip-budget", "scripts/ci/stdlib-doc-skip-budget.txt", "--full-budget", "stdlib/src"],
                    "📖 Running stdlib /// doc-comment examples...",
                    "✅ Stdlib doc-comment examples complete"),
}


def cmd_run_lang(args):
    """`run-test-stdlib`, `-bunit`, `-metamorphic`, `-learn`: the `beamtalk` in target/debug.

    The plain binary from `bins`, never the one a nextest archive extracts (BT-4749).
    """
    sub, cwd, tail, start, done = LANG[args.what]
    if not require_build(f"run-test-{args.what}"):
        return 1
    out(start)
    rc = run([str(beamtalk_exe()), sub, "--warnings-as-errors", "--quiet", *split_extra(args.extra), *tail],
             cwd=ROOT / cwd, env=beamtalk_env())
    if rc == 0:
        out(done)
    return rc


def has_dependencies(package):
    """Whether a package's `beamtalk.toml` declares `[dependencies]`: building it fetches them."""
    manifest = tomllib.loads((package / "beamtalk.toml").read_text(encoding="utf-8"))
    return bool(manifest.get("dependencies"))


def example_dirs(need):
    """The example packages `run-*-examples` covers: every one, since these recipes stay offline and
    no example here has `[dependencies]`. An example that needs a dependency belongs in
    github.com/jamesc/beamtalk-examples, which has its own CI, so one here is an error, not a skip."""
    dirs = sorted(d for d in (ROOT / "examples").iterdir()
                  if (d / need).exists() and (d / "beamtalk.toml").is_file())
    with_deps = [d.name for d in dirs if has_dependencies(d)]
    if with_deps:
        raise SystemExit(f"❌ examples with [dependencies] ({', '.join(with_deps)}): building them fetches from "
                         "GitHub, and examples CI stays offline. Move them to github.com/jamesc/beamtalk-examples.")
    return dirs


def sweep_constructors(package):
    """Run every constructor of a built example, and check that each leaves nothing tied to the
    process that sent it (ADR 0167 §4, `beamtalk_constructor_sweep`)."""
    paths = [*sorted((RUNTIME / "_build/default/lib").glob("*/ebin")),
             RUNTIME / "apps/beamtalk_stdlib/ebin", package / "_build/dev/ebin"]
    return run(["erl", "-noshell", "-pa", *map(str, paths), "-run", "beamtalk_constructor_sweep", "main",
                str(package / "_build/dev/ebin")])


def cmd_run_example_docs(args):
    """`run-test-example-docs`: the `///` examples of each example package (BT-7040)."""
    if not require_build("run-test-example-docs"):
        return 1
    exe = str(beamtalk_exe())
    out("📖 Running the examples' /// doc-comment examples...")
    failed = [d.name for d in example_dirs("beamtalk.toml")
              if (d / "src").is_dir()
              and run([exe, "test-docs", "--doc-comments", "src"], cwd=d, env=beamtalk_env()) != 0]
    if failed:
        out(f"❌ doc-comment examples failed in: {', '.join(failed)}")
        return 1
    out("✅ Example doc-comment examples complete")
    return 0


def cmd_run_examples(args):
    """`run-test-examples` and `run-build-examples`: per example package, with the built `beamtalk`."""
    recipe = "run-build-examples" if args.build else "run-test-examples"
    if not require_build(recipe):
        return 1
    exe = str(beamtalk_exe())
    if args.build:
        out("🔨 Building examples...")
        # Each example is its own package: build per package so cross-file class
        # lookups resolve (a manifest-less `build examples/` has no class index; BT-4747).
        for d in example_dirs("beamtalk.toml"):
            out(f"  Building {d.name}...")
            rc = run([exe, "build", str(d)], env=beamtalk_env())
            if rc != 0:
                return rc
        out("✅ Examples build complete")
        return 0
    out("🧪 Testing examples...")
    passed = failed = 0
    for d in example_dirs("test"):
        if not (d / "test").is_dir():
            continue
        out(f"  Testing {d.name}...")
        if run([exe, "test", "--warnings-as-errors"], cwd=d, env=beamtalk_env()) == 0 \
                and sweep_constructors(d) == 0:
            passed += 1
        else:
            out(f"❌ {d.name} tests failed")
            failed += 1
    if failed:
        out(f"❌ {failed} example(s) failed, {passed} passed")
        return 1
    out(f"✅ All example tests passed ({passed} packages)")
    return 0


def cmd_doctests(args):
    """`test-doctests`: `cargo test --doc` over the workspace. nextest cannot run doctests and
    running a test binary does not either, so they are the `build-rust-tests` job's (they need the full
    target directory). With `--shard N`, only shard 1 runs them (what `test-rust-shard` did)."""
    if args.shard and args.shard != "1":
        return 0
    out("📖 Running doctests...")
    rc = cargo_summary(["cargo", "test", "--doc", "--quiet"])
    if rc == 0:
        out("✅ Doctests complete")
    return rc


# ── unix-only recipes ──────────────────────────────────────────────────────────

AND = "--and"


def cmd_linux_only(args):
    """Run the command on Linux; elsewhere say in one line what is left out and which CI job runs it.

    For the test of a script that itself only runs on Linux (BT-7246). A check that merely
    uses a GNU option is made portable instead.
    """
    if not sys.platform.startswith("linux"):
        out(f"⏭️  {args.name}: left out here, {args.why}. CI's `{args.job}` job runs it on Linux.")
        return 0
    return run(args.command)


def cmd_unix_only(args):
    """Run the commands (separated by `--and`) on Unix; on Windows say the recipe is skipped.

    These recipes shell out to bash or escript, so Windows has never run them and
    Linux CI covers them. The skip message is the one the hand-written
    `[windows]` twins printed.
    """
    if IS_WINDOWS:
        out(args.message or f"{args.name}: skipped on Windows (covered by Linux CI)")
        return 0
    commands, current = [], []
    for token in args.command:
        if token == AND:
            commands.append(current)
            current = []
        else:
            current.append(token)
    commands.append(current)
    for cmd in commands:
        rc = run(cmd)
        if rc != 0:
            return rc
    return 0


# ── build and clean recipes ────────────────────────────────────────────────────


def _make_writable_and_retry(func, path, _exc):
    """`rmtree` onerror: clear a read-only bit (git objects, node_modules) and retry."""
    os.chmod(path, stat.S_IWRITE)
    func(path)


def rm_rf(path, strict):
    """`rm -rf` (strict=False: errors ignored, as `|| true`) or `Remove-Item -Recurse -Force`."""
    path = Path(path)
    if not path.exists() and not path.is_symlink():
        return
    try:
        if path.is_dir() and not path.is_symlink():
            if sys.version_info >= (3, 12):
                shutil.rmtree(path, onexc=_make_writable_and_retry)
            else:
                shutil.rmtree(path, onerror=_make_writable_and_retry)
        else:
            path.unlink()
    except OSError as e:
        if strict:
            out(f"❌ could not remove {path}: {e}")
            raise SystemExit(1)


def cmd_rm_rf(args):
    for path in args.paths:
        rm_rf(ROOT / path, strict=True)
    return 0


def cmd_clean_rust(_args):
    """Devcontainers mount `target` as a volume cache: empty it instead of deleting the mount point."""
    target = ROOT / "target"
    if have("mountpoint") and subprocess.call(resolve(["mountpoint", "-q", "target"]), cwd=ROOT) == 0:
        for child in target.iterdir():
            rm_rf(child, strict=False)
        return 0
    return run(["cargo", "clean", "--quiet"], cwd=ROOT)


def cmd_purge_cargo_cache(_args):
    cache = Path.home() / ".cargo" / "registry" / "cache"
    out(f"⚠️  This will delete {cache} (affects all Rust projects)")
    out("Press Enter to continue or Ctrl+C to cancel...")
    try:
        input()
    except EOFError:
        return 1
    rm_rf(cache, strict=True)
    return 0


def cmd_erlang_compile(_args):
    """`rebar3 compile` in `runtime/` (the recipe's working directory).

    Lock-guarded on Linux (BT-2471): a fresh remote session's SessionStart hook may
    be running `rebar3 compile` against this same `runtime/_build/` in the
    background; rebar3, unlike Cargo's locked `target/`, has no guard against two
    concurrent writers to one output tree. `flock` (blocking, not `-n`) makes this
    wait for that warmer rather than race it. The warmer only runs on
    `CLAUDE_CODE_REMOTE=true` Linux sandboxes (`.claude/hooks/worktree-init.sh`), so
    macOS and Windows have no concurrent writer to guard against, and no preinstalled
    `flock` either (the macOS CI runner lacks it): both skip the lock.
    """
    cmd = ["rebar3", "compile"]
    if sys.platform.startswith("linux"):
        cmd = ["flock", ".rebar3-compile.lock", *cmd]
    return run(cmd)


def port_open(port):
    try:
        with socket.create_connection(("127.0.0.1", port), timeout=0.5):
            return True
    except OSError:
        return False


def cmd_hex_bridge(_args):
    """Ensure the loopback hex-bridge proxy is up before any rebar3/mix dep fetch.

    Cloud containers only (gated on CLAUDE_CODE_REMOTE): a session can outlive the
    SessionStart launch, and a dead bridge makes `rebar3 compile` fail to fetch Hex
    packages. A no-op elsewhere and on Windows, which has no cloud-sandbox bridge.
    See scripts/hex-bridge-proxy.py.
    """
    if IS_WINDOWS or os.environ.get("CLAUDE_CODE_REMOTE") != "true":
        return 0
    port = int(os.environ.get("HEX_BRIDGE_PORT", "18081"))
    script = ROOT / "scripts/hex-bridge-proxy.py"
    if not script.is_file() or port_open(port):
        return 0
    out(f"↻ hex-bridge proxy down — starting on :{port}")
    subprocess.Popen([sys.executable, str(script)], cwd=ROOT, stdin=subprocess.DEVNULL,
                     stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, start_new_session=True)
    for _ in range(20):
        if port_open(port):
            return 0
        time.sleep(0.1)
    # Deliberately exit 0: let `rebar3 compile` fail with its own connection error
    # (more actionable) rather than aborting the build here.
    sys.stderr.write(f"⚠ hex-bridge proxy did not come up on :{port}\n")
    return 0


def human_size(n):
    for unit in ("B", "K", "M", "G"):
        if n < 1024 or unit == "G":
            return f"{n:.0f}{unit}" if unit == "B" else f"{n:.1f}{unit}"
        n /= 1024


def cmd_build_vscode(_args):
    """`build-vscode`: bundle the debug LSP into the extension and compile it."""
    out("🔨 Building VS Code extension for local development...")
    if not have("npm"):
        out("❌ npm not found (needed for VS Code extension)")
        return 1
    name = "beamtalk-lsp.exe" if IS_WINDOWS else "beamtalk-lsp"
    src = ROOT / "target" / "debug" / name
    if not src.is_file():
        out(f"❌ Debug LSP binary not found at target/debug/{name}")
        out("   Build first: just build-lsp")
        return 1
    bin_dir = ROOT / "editors/vscode/bin"
    bin_dir.mkdir(parents=True, exist_ok=True)
    tmp = bin_dir / f".{name}.tmp.{os.getpid()}"
    shutil.copyfile(src, tmp)
    tmp.chmod(0o755)
    os.replace(tmp, bin_dir / name)
    out(f"   Bundled debug {name} ({human_size((bin_dir / name).stat().st_size)})")
    vscode = ROOT / "editors/vscode"
    rc = run(["npm", "ci", "--quiet"], cwd=vscode)
    if rc != 0:
        return rc
    rc = run(["npm", "run", "compile"], cwd=vscode)
    if rc != 0:
        return rc
    out("✅ VS Code extension built for local install from editors/vscode")
    return 0


# ── dist and install recipes ───────────────────────────────────────────────────


def steps(cmds, cwd=None, env=None):
    """Run each command in order; return the first non-zero exit code, else 0."""
    for cmd in cmds:
        rc = run(cmd, cwd=cwd, env=env)
        if rc != 0:
            return rc
    return 0


def cmd_test_desktop(_args):
    """`test-desktop`: the Tauri app crate's own tests (it is outside the Cargo workspace)."""
    (ROOT / "dist-liveview").mkdir(exist_ok=True)
    return steps([
        # desktop/src-tauri is outside the workspace, so `just clippy` skips it (BT-5087).
        ["cargo", "clippy", "--locked", "--all-targets", "--", "-D", "warnings"],
        ["cargo", "test", "--locked"],
        # The picker frontend's IPC bridge (BT-5194); node expands the glob itself.
        ["node", "--test", "../ui/test/*.test.mjs"],
    ], cwd=ROOT / "desktop/src-tauri")


def cmd_dist_desktop_platform(args):
    """`dist-desktop-platform BUNDLES`: Tauri bundle(s) around a freshly built dist-liveview/ release."""
    entry = "bt_attach.bat" if IS_WINDOWS else "server"
    launcher = ROOT / "dist-liveview/bin" / entry
    if not (launcher.is_file() and (IS_WINDOWS or os.access(launcher, os.X_OK))):
        out(f"❌ dist-liveview/bin/{entry} not found. Run 'just dist-liveview' first.")
        return 1
    if not have("cargo-tauri"):
        out('❌ cargo-tauri not found. Install: cargo install tauri-cli --version "=2.12.6" --locked')
        return 1
    version = (ROOT / "VERSION").read_text(encoding="utf-8").strip()
    out(f"📦 Building desktop app v{version} ({args.bundles})...")
    build = ["cargo", "tauri", "build", "--bundles", args.bundles]
    if not IS_WINDOWS:
        rc = run([*build, "--config", json.dumps({"version": version}, separators=(",", ":"))],
                 cwd=ROOT / "desktop")
    else:
        # The version is overridden through a temp *file* on Windows, as the PowerShell
        # twin did (BT-2988): Windows PowerShell 5.1 mangled inline JSON quotes in a
        # native command's argv, and `--config <path>` is the CLI's documented form.
        import tempfile
        with tempfile.NamedTemporaryFile("w", suffix=".json", prefix="beamtalk-tauri-config-",
                                         delete=False, encoding="utf-8") as f:
            f.write(json.dumps({"version": version}, separators=(",", ":")))
        try:
            rc = run([*build, "--config", f.name], cwd=ROOT / "desktop")
        finally:
            Path(f.name).unlink(missing_ok=True)
    if rc != 0:
        return rc
    out("✅ Desktop app bundle(s) in desktop/src-tauri/target/release/bundle/")
    return 0


AGENT_FILES = "editors/liveview/priv/agent"
AGENT_APPS = ("beamtalk_runtime", "beamtalk_stdlib", "agents")


def agent_files_missing(root):
    """The apps of `AGENT_APPS` that `root` has no compiled code for."""
    return [app for app in AGENT_APPS if not (Path(root) / app / "ebin" / f"{app}.app").is_file()]


def cmd_liveview_agent_files(_args):
    """`liveview-agent-files`: what the IDE's own Beamtalk runtime is made of (BT-7277, ADR 0169).

    The compiled runtime and stdlib of this checkout, and the pinned `agents` package
    compiled with it, in editors/liveview/priv/agent/. BEAM files only, so one platform's
    are every platform's. Needs a finished build and the front's Mix dependencies.
    """
    target = ROOT / AGENT_FILES
    rm_rf(target, strict=True)
    built = [ROOT / "target" / profile / f"beamtalk{EXE}" for profile in ("debug", "release")]
    beamtalk = next((b for b in built if b.is_file()), None)
    source = ROOT / "editors/liveview/deps/beamtalk_agents"
    if beamtalk is None:
        out("❌ No beamtalk in target/. Run 'just build' first.")
        return 1
    if not (source / "beamtalk.toml").is_file():
        out("❌ editors/liveview/deps/beamtalk_agents not found. Run 'mix deps.get' in editors/liveview first.")
        return 1
    with tempfile.TemporaryDirectory(prefix="beamtalk-agent-files-") as d:
        lib = Path(d) / "lib"
        rc = run(bash_script("scripts/install-otp-apps.sh", str(lib)), cwd=ROOT)
        if rc != 0:
            return rc
        # A copy: the build writes beside the source, and Mix owns that directory.
        work = Path(d) / "agents"
        work.mkdir()
        shutil.copy(source / "beamtalk.toml", work)
        shutil.copytree(source / "src", work / "src")
        rc = run([str(beamtalk), "build"], cwd=work)
        if rc != 0:
            return rc
        shutil.copytree(work / "_build/dev/ebin", lib / "agents/ebin", ignore=shutil.ignore_patterns("*.core"))
        for app in AGENT_APPS:
            shutil.copytree(lib / app / "ebin", target / app / "ebin")
        shutil.copy(source / "LICENSE", target / "agents")
    problem = agent_files_problem(target)
    if problem:
        rm_rf(target, strict=True)
        out(f"❌ The built runtime can't be used for the IDE: {problem}. Run 'just build'.")
        return 1
    vsn = app_version(target / "beamtalk_runtime/ebin/beamtalk_runtime.app")
    size = sum(f.stat().st_size for f in target.rglob("*") if f.is_file())
    out(f"✅ The IDE's agent files are in {AGENT_FILES}/ ({size / 1e6:.1f} MB, runtime {vsn})")
    return 0


def agent_files_problem(directory):
    """Why the IDE of this checkout can't use these files, or None: incomplete, or another version's."""
    missing = agent_files_missing(directory)
    if missing:
        return f"{', '.join(missing)} missing"
    vsn = app_version(Path(directory) / "beamtalk_runtime/ebin/beamtalk_runtime.app")
    version = (ROOT / "VERSION").read_text(encoding="utf-8").strip()
    return None if (vsn or "").split("-")[0] == version.split("-")[0] else f"it is {vsn}, not {version}"


def provide_agent_files():
    """`priv/agent` for the release: a directory made elsewhere, this checkout's build, or nothing."""
    target = ROOT / AGENT_FILES
    given = os.environ.get("BEAMTALK_AGENT_FILES")
    if given:
        problem = agent_files_problem(given)
        if problem:
            out(f"❌ BEAMTALK_AGENT_FILES={given} can't be used: {problem}.")
            return 1
        if Path(given).resolve() != target.resolve():
            rm_rf(target, strict=True)
            shutil.copytree(given, target)
        return 0
    if any((ROOT / "target" / profile / f"beamtalk{EXE}").is_file() for profile in ("debug", "release")):
        return cmd_liveview_agent_files(None)
    rm_rf(target, strict=True)
    out("⚠️  No built Beamtalk in this checkout, so this IDE can't run the coding agent. "
        "To include it, run 'just build' first.")
    return 0


def cmd_dist_liveview(_args):
    """`dist-liveview`: an ERTS-embedded release of the LiveView IDE in dist-liveview/ (BT-2513)."""
    liveview = ROOT / "editors/liveview"
    env = {**os.environ, "MIX_ENV": "prod"}
    if not IS_WINDOWS:
        # `+fnu` makes Erlang read filenames as UTF-8 on filesystems that do not tag an
        # encoding (Linux); Windows file names are always native UTF-16 (BT-2988).
        env["ELIXIR_ERL_OPTIONS"] = os.environ.get("ELIXIR_ERL_OPTIONS") or "+fnu"
    out("📦 Building LiveView IDE release (bt_attach)...")
    rc = run(["mix", "deps.get", "--only", "prod"], cwd=liveview, env=env)
    if rc == 0:
        rc = provide_agent_files()
    if rc == 0:
        rc = steps([["mix", "assets.setup"], ["mix", "assets.deploy"]], cwd=liveview, env=env)
    if rc != 0:
        return rc
    rm_rf(ROOT / "dist-liveview", strict=True)
    # phx.digest (part of assets.deploy) writes digested copies and cache_manifest.json
    # into priv/static/ next to the tracked originals; the release embeds its own copies,
    # so restore the source tree.
    rc = steps([["mix", "release", "--overwrite", "--path", str(ROOT / "dist-liveview")],
                ["mix", "phx.digest.clean", "--all"]], cwd=liveview, env=env)
    if rc != 0:
        return rc
    out("✅ LiveView IDE release ready in dist-liveview/")
    if IS_WINDOWS:
        out("   Run: PORT=... BT_ATTACH_BIND_IP=... BT_ATTACH_NODE_SUFFIX=... BT_WORKSPACE_NODE=... "
            "BT_WORKSPACE_COOKIE_FILE=... SECRET_KEY_BASE=... PHX_SERVER=true "
            "dist-liveview\\bin\\bt_attach.bat start")
        out("   (no bin\\server equivalent — beamtalk-desktop-broker's Windows spawn path sets these "
            "directly, BT-2988)")
    else:
        out("   Run: dist-liveview/bin/server <workspace-id>   (resolves node+cookie like 'just web')")
        out("   Or:  PHX_SERVER=true SECRET_KEY_BASE=... dist-liveview/bin/bt_attach start")
    return 0


def cmd_dist_vscode_platform(args):
    """`dist-vscode-platform TARGET`: the VS Code extension .vsix for one platform target."""
    out(f"📦 Building VS Code extension for {args.target}...")
    if not have("npm"):
        out("❌ npm not found (needed for VS Code extension)")
        return 1
    rc = steps([
        ["npm", "ci", "--quiet"],
        ["npx", "--no-install", "vsce", "package", "--target", args.target,
         "--out", f"../../beamtalk-{args.target}.vsix"],
    ], cwd=ROOT / "editors/vscode")
    if rc != 0:
        return rc
    out(f"✅ VS Code extension: beamtalk-{args.target}.vsix")
    return 0


def bash_script(script, *script_args):
    """argv that runs a repo bash script: directly on Unix, through Git Bash on Windows."""
    if IS_WINDOWS:
        bash = windows_git_bash()
        if not bash:
            out(f"❌ Git Bash not found (looked beside git.exe and in {program_files()}\\Git)")
            raise SystemExit(1)
        return [bash, script, *script_args]
    return [str(ROOT / script), *script_args]


def install_file(src, dst, mode):
    """`install -m MODE SRC DST`: replace DST atomically (a running binary cannot be overwritten)."""
    tmp = Path(f"{dst}.tmp.{os.getpid()}")
    shutil.copyfile(src, tmp)
    tmp.chmod(mode)
    os.replace(tmp, dst)


# Read by crates/beamtalk-core/src/install_modules.rs, which removes the modules an archive
# unpacked over an older version leaves behind. `just test-install` runs both ends.
MODULE_LIST = "lib/beamtalk/modules.txt"


def write_module_list(prefix):
    """List the installed `.beam` files, with the version they were built as."""
    lib = Path(prefix) / "lib/beamtalk/lib"
    version = app_version(lib / "beamtalk_runtime/ebin/beamtalk_runtime.app")
    modules = sorted(beam.relative_to(lib).as_posix() for beam in lib.glob("*/ebin/*.beam"))
    text = "".join(f"{line}\n" for line in (f"version {version}", f"modules {len(modules)}", *modules))
    lib.mkdir(parents=True, exist_ok=True)
    (Path(prefix) / MODULE_LIST).write_bytes(text.encode("utf-8"))


def install_layout(prefix):
    """Copy the release build into the installed layout under `prefix` (BT-5077, ADR 0072).

    The one implementation behind `install` (Unix) and `dist` (every platform);
    `dist` on Windows used to repeat it by hand.
    """
    exe = ".exe" if IS_WINDOWS else ""
    release = ROOT / "target/release"
    for name in RELEASE_BINARIES:
        if not (release / (name + exe)).is_file():
            out(f"❌ {name} not found. Run 'just build-release' first.")
            return 1
    prefix = Path(prefix)
    (prefix / "bin").mkdir(parents=True, exist_ok=True)
    for name in RELEASE_BINARIES:
        install_file(release / (name + exe), prefix / "bin" / (name + exe), 0o755)
    # OTP application directories (rebar3 build output, plus the stdlib class beams
    # from `build-stdlib`'s own output dir; see the script's header).
    # Start with empty ebin directories, so a module this build no longer has does not stay
    # in a reused prefix (BT-5877); the module list goes first and is written last.
    lib = prefix / "lib/beamtalk/lib"
    (prefix / MODULE_LIST).unlink(missing_ok=True)
    for ebin in lib.glob("*/ebin"):
        rm_rf(ebin, strict=True)
    rc = run(bash_script("scripts/install-otp-apps.sh", str(lib)), cwd=ROOT)
    if rc != 0:
        out(f"❌ Installing OTP apps into {prefix} failed.")
        return rc
    write_module_list(prefix)
    # OTP application include directories (for native Erlang compilation).
    # The one copy: package-release.sh's Windows staging block used to repeat this (BT-6334).
    for app in ("beamtalk_runtime",):
        headers = sorted((ROOT / "runtime/apps" / app / "include").glob("*.hrl"))
        if not headers:
            out(f"❌ No .hrl headers found in runtime/apps/{app}/include. Run 'just build-erlang' first.")
            return 1
        dest = lib / app / "include"
        dest.mkdir(parents=True, exist_ok=True)
        for h in headers:
            install_file(h, dest / h.name, 0o644)
    # Bundled rebar3 escript (ADR 0072: needed for `beamtalk build` hex deps)
    rebar3 = ROOT / "runtime/tools/rebar3"
    if not rebar3.is_file():
        out("❌ Bundled rebar3 not found at runtime/tools/rebar3.")
        return 1
    (prefix / "lib/beamtalk/tools").mkdir(parents=True, exist_ok=True)
    install_file(rebar3, prefix / "lib/beamtalk/tools/rebar3", 0o755)
    # share/ data: stdlib sources (LSP navigation), curated FFI stubs (ADR 0075 layer 3)
    # and the generated MCP example corpus (BT-4614): scripts/install-share.sh.
    rc = run(bash_script("scripts/install-share.sh", str(prefix / "share")), cwd=ROOT)
    if rc != 0:
        out(f"❌ Installing share/ into {prefix} failed.")
    return rc


def cmd_install(args):
    # The installer's own check: running workspaces of this install would break (BT-7095).
    rc = run(bash_script("scripts/install.sh", "--check-running", "--prefix", args.prefix), cwd=ROOT)
    if rc != 0:
        return rc
    out(f"📦 Installing beamtalk to {args.prefix}...")
    rc = install_layout(args.prefix)
    if rc != 0:
        return rc
    p = args.prefix
    out(f"✅ Installed beamtalk to {p}")
    out(f"   Binary:  {p}/bin/beamtalk")
    out(f"   LSP:     {p}/bin/beamtalk-lsp")
    out(f"   MCP:     {p}/bin/beamtalk-mcp")
    out(f"   Runtime: {p}/lib/beamtalk/lib/")
    out(f"   Sources: {p}/share/beamtalk/stdlib/src/")
    return 0


def cmd_dist(_args):
    out("📦 Creating distribution in dist/...")
    rm_rf(ROOT / "dist", strict=True)
    rc = install_layout(ROOT / "dist")
    if rc != 0:
        return rc
    out("✅ Distribution ready in dist/")
    out("   Run: " + ("dist\\bin\\beamtalk.exe repl" if IS_WINDOWS else "dist/bin/beamtalk repl"))
    return 0


def app_version(app_file):
    """The `vsn` in a built `.app` file, or None."""
    app_file = Path(app_file)
    vsn = re.search(r'\{vsn,\s*"([^"]*)"\}', app_file.read_text(encoding="utf-8")) if app_file.is_file() else None
    return vsn.group(1) if vsn else None


def cmd_check_dist_versions(_args):
    """Every Beamtalk app in dist/ carries the version of dist's `beamtalk` (BT-7124).

    rebar3 reads an app's version from `scripts/version.escript` through a port with both
    `exit_status` and `eof`. On Windows such a port can lose the end of the output, and the app
    is then built with an empty or cut version, without an error.
    """
    exe = ROOT / "dist/bin" / ("beamtalk.exe" if IS_WINDOWS else "beamtalk")
    words = subprocess.run([str(exe), "--version"], check=True, capture_output=True,
                           encoding="utf-8").stdout.split()
    # `--version` marks a build with uncommitted changes (`compose_build_id`), a `vsn` doesn't.
    want = words[1].removesuffix(".dirty") if len(words) > 1 else None
    apps = sorted((ROOT / "dist/lib/beamtalk/lib").glob("beamtalk_*/ebin/beamtalk_*.app"))
    if not want or not apps:
        out(f"❌ Nothing to compare in dist/: `beamtalk --version` says {want!r}, {len(apps)} Beamtalk apps.")
        return 1
    wrong = [(app.stem, app_version(app)) for app in apps if app_version(app) != want]
    for name, vsn in wrong:
        out(f"❌ {name} was built with version {vsn!r}, but beamtalk is {want!r}.")
    if wrong:
        return 1
    out(f"✅ {len(apps)} Beamtalk apps in dist/ have version {want}")
    return 0


def cmd_stamp(args):
    """`lint-<lang>`'s last step: record the lint stamp the pre-push hook checks.

    The stamps (scripts/lint-stamp.sh) are a Unix feature of the hook, so on
    Windows this does nothing, as the `[windows]` twins of those recipes did.
    """
    if IS_WINDOWS:
        return 0
    return run([str(ROOT / "scripts/lint-stamp.sh"), "write", args.lang])


def program_files():
    return os.environ.get("ProgramFiles", "C:\\Program Files")


def windows_git_bash():
    """Git for Windows' bash.exe, named explicitly so a WSL `bash.exe` on PATH is never picked (BT-5549)."""
    git = shutil.which("git")
    candidates = []
    if git:
        candidates.append(Path(git).resolve().parent.parent / "bin" / "bash.exe")
    candidates.append(Path(program_files()) / "Git" / "bin" / "bash.exe")
    for c in candidates:
        if c.is_file():
            return str(c)
    return None


def cmd_git_bash(args):
    """Run a bash script: `bash` on Unix, Git Bash on Windows."""
    if IS_WINDOWS:
        bash = windows_git_bash()
        if not bash:
            out(f"{args.name}: Git Bash not found (looked beside git.exe and in "
                f"{program_files()}\\Git)")
            return 1
    else:
        bash = "bash"
    return run([bash, args.script, *args.script_args])


def main(argv=None):
    utf8_stdio()
    p = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = p.add_subparsers(dest="command", required=True)
    s = sub.add_parser("runtime")
    s.add_argument("--epmd-port", required=True)
    s.add_argument("--run-only", action="store_true")
    s.add_argument("--one-node", action="store_true", help="`rebar3 eunit` in one node")
    s.add_argument("--check-groups", action="store_true",
                   help="run one node, then the node groups, and compare the test cases of both")
    s.set_defaults(fn=cmd_runtime)
    s = sub.add_parser("isolation")
    s.add_argument("--epmd-port", required=True)
    s.add_argument("isolation_args", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_isolation)
    sub.add_parser("runtime-paths").set_defaults(fn=cmd_runtime_paths)
    sub.add_parser("check-path-modules").set_defaults(fn=cmd_check_path_modules)
    s = sub.add_parser("slow-cli")
    s.add_argument("--filterset", required=True)
    s.add_argument("--names", required=True)
    s.add_argument("--archive", required=True)
    s.set_defaults(fn=cmd_slow_cli)
    s = sub.add_parser("rm-rf")
    s.add_argument("paths", nargs="+")
    s.set_defaults(fn=cmd_rm_rf)
    for name, fn in (("clean-rust", cmd_clean_rust), ("purge-cargo-cache", cmd_purge_cargo_cache),
                     ("erlang-compile", cmd_erlang_compile), ("hex-bridge", cmd_hex_bridge),
                     ("build-vscode", cmd_build_vscode)):
        sub.add_parser(name).set_defaults(fn=fn)
    for name, fn in (("test-desktop", cmd_test_desktop), ("dist-liveview", cmd_dist_liveview),
                     ("liveview-agent-files", cmd_liveview_agent_files),
                     ("dist", cmd_dist), ("check-dist-versions", cmd_check_dist_versions)):
        sub.add_parser(name).set_defaults(fn=fn)
    s = sub.add_parser("dist-desktop-platform")
    s.add_argument("bundles")
    s.set_defaults(fn=cmd_dist_desktop_platform)
    s = sub.add_parser("dist-vscode-platform")
    s.add_argument("target")
    s.set_defaults(fn=cmd_dist_vscode_platform)
    s = sub.add_parser("install")
    s.add_argument("prefix")
    s.set_defaults(fn=cmd_install)
    s = sub.add_parser("stamp")
    s.add_argument("lang")
    s.set_defaults(fn=cmd_stamp)
    s = sub.add_parser("git-bash")
    s.add_argument("name")
    s.add_argument("script")
    s.add_argument("script_args", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_git_bash)
    s = sub.add_parser("linux-only")
    s.add_argument("--job", required=True)
    s.add_argument("--why", required=True)
    s.add_argument("name")
    s.add_argument("command", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_linux_only)
    s = sub.add_parser("unix-only")
    s.add_argument("--message", default="")
    s.add_argument("name")
    s.add_argument("command", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_unix_only)
    s = sub.add_parser("rust")
    s.add_argument("--crate", default="")
    s.add_argument("--filterset", required=True)
    s.add_argument("--skip-cargo-args", default="")
    s.add_argument("--partition", default="")
    s.add_argument("--lib-kinds", required=True)
    s.set_defaults(fn=cmd_rust)
    sub.add_parser("build-bins").set_defaults(fn=cmd_build_bins)
    s = sub.add_parser("pack-rust-tests")
    s.add_argument("archive")
    s.set_defaults(fn=cmd_pack_rust_tests)
    s = sub.add_parser("pack-build")
    s.add_argument("dir")
    s.set_defaults(fn=cmd_pack_build)
    s = sub.add_parser("pack-plain")
    s.add_argument("dir")
    s.set_defaults(fn=cmd_pack_plain)
    s = sub.add_parser("unpack-build")
    s.add_argument("dir")
    s.set_defaults(fn=cmd_unpack_build)
    s = sub.add_parser("run-rust")
    s.add_argument("--recipe", required=True)
    s.add_argument("--title", required=True)
    s.add_argument("--done", required=True)
    s.add_argument("--archive", required=True)
    s.add_argument("--filterset", required=True)
    s.add_argument("--partition", default="")
    s.set_defaults(fn=cmd_run_rust)
    s = sub.add_parser("run-archived")
    s.add_argument("suite", choices=sorted(ARCHIVED))
    s.add_argument("--archive", required=True)
    s.set_defaults(fn=cmd_run_archived)
    s = sub.add_parser("coverage-live-suites")
    s.add_argument("--target-dir", required=True)
    s.add_argument("--epmd-port", type=int, required=True)
    s.add_argument("libtest_args", nargs="*")
    s.set_defaults(fn=cmd_coverage_live_suites)
    s = sub.add_parser("run-hermetic-home")
    s.add_argument("--archive", required=True)
    s.set_defaults(fn=cmd_run_hermetic_home)
    s = sub.add_parser("run-lang")
    s.add_argument("what", choices=sorted(LANG))
    s.add_argument("extra", nargs="?", default="")
    s.set_defaults(fn=cmd_run_lang)
    s = sub.add_parser("run-example-docs")
    s.set_defaults(fn=cmd_run_example_docs)
    s = sub.add_parser("run-examples")
    s.add_argument("--build", action="store_true")
    s.set_defaults(fn=cmd_run_examples)
    s = sub.add_parser("doctests")
    s.add_argument("--shard", default="")
    s.set_defaults(fn=cmd_doctests)
    args = p.parse_args(argv)
    return args.fn(args)


if __name__ == "__main__":
    sys.exit(main())
