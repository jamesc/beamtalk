# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""The bodies of the Justfile recipes that were bash + PowerShell twins (BT-6048).

Each recipe used to be a bash body plus a hand-written PowerShell twin. They live
here once, so one file is read on every platform and the two cannot drift
unnoticed. The Justfile keeps a one-line dispatch:

    python scripts/ci/just_recipes.py <command> [args...]

Commands: runtime, runtime-paths, corpus, slow-cli, fixture-readers, rust, cargo-summary,
check-path-modules, list-path-modules, unix-only, stamp, git-bash.

Each recipe behaves the same on every platform. Where the old Unix and Windows
bodies had drifted, one side was chosen (see "Behaviour changes" in the BT-6048
pull requests).
"""

import argparse
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RUNTIME = ROOT / "runtime"
IS_WINDOWS = os.name == "nt"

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


def cmd_runtime(args):
    """`test-runtime`: both EUnit halves; run from `runtime/` (the recipe's working dir)."""
    env = {**os.environ, "BEAMTALK_NO_FILE_LOG": "1", "BEAMTALK_NO_FOREGROUND_PRUNE": "1"}
    env["ERL_EPMD_PORT"] = os.environ.get("ERL_EPMD_PORT") or args.epmd_port
    out("🧪 Running Erlang runtime unit tests...")
    for label, extra in (("EUnit runtime+workspace+compiler", []),
                         ("EUnit stdlib", ["--dir=apps/beamtalk_stdlib/test"])):
        rc = eunit(label, extra, env)
        if rc != 0:
            return rc
    out("✅ Runtime tests complete")
    return 0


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


def cmd_list_path_modules(_args):
    for m in path_modules()[0]:
        out(m)
    return 0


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


def cmd_corpus(args):
    out("🧬 Running the Rust corpus tier (state-threading agreement and corpus proofs)...")
    if have("cargo-nextest"):
        cmd = ["cargo", "nextest", "run", *NEXTEST, "-E", args.filterset]
        if args.partition:
            cmd += ["--partition", args.partition]
        rc = run(cmd)
        if rc != 0:
            return rc
    else:
        out("cargo-nextest not found: the corpus tier already ran inside "
            "test-rust's cargo test fallback (no tiering without nextest)")
    out("✅ Rust corpus tier complete")
    return 0


def cmd_slow_cli(args):
    """`test-cli-slow` and `check-slow-cli-tier` (BT-6049): the slow `beamtalk-cli` tier.

    `--check-only` fails if a name in `slow_cli_test_names` matches no test: the
    fast tier excludes the filterset by name, so a rename would otherwise quietly
    move the test back to the fast tier (or a deletion leave a stale name behind).
    Without it, runs the tier (the recipe has run the check first).
    """
    if args.check_only:
        out("🐢 Checking the slow beamtalk-cli tier names match tests...")
    else:
        out("🐢 Running the slow beamtalk-cli end-to-end tier (release build and boot tests)...")
    if not have("cargo-nextest"):
        out("cargo-nextest not found: the slow CLI tier already ran inside "
            "test-rust's cargo test fallback (no tiering without nextest)")
        out("✅ Slow beamtalk-cli tier complete")
        return 0
    if args.check_only:
        # stdout is the JSON listing; build output stays on stderr.
        proc = subprocess.run(
            resolve(["cargo", "nextest", "list", *NEXTEST[:4], "--message-format", "json",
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
    rc = run(["cargo", "nextest", "run", *NEXTEST, "-E", args.filterset])
    if rc != 0:
        return rc
    out("✅ Slow beamtalk-cli tier complete")
    return 0


def cmd_fixture_readers(args):
    if IS_WINDOWS:
        out("test-fixture-readers: skipped on Windows (covered by Linux CI)")
        return 0
    out("🧬 Running the corpus-tier tests that read the shared runtime fixtures...")
    if have("cargo-nextest"):
        rc = run(["cargo", "nextest", "run", *NEXTEST, "-E", args.filterset])
        if rc != 0:
            return rc
    else:
        out("cargo-nextest not found: these tests already ran inside test-rust's cargo test fallback")
    out("✅ Shared-fixture reader tests complete")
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


def cmd_cargo_summary(args):
    """`test-integration` / `test-mcp`: `cargo test ARGS`, summary lines only."""
    out(f"🧪 Running {args.what}...")
    rc = cargo_summary(["cargo", "test", *args.cargo_args])
    if rc != 0:
        return rc
    out(f"✅ {args.done}")
    return 0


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


# ── unix-only recipes ──────────────────────────────────────────────────────────

AND = "--and"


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
    for stream in (sys.stdout, sys.stderr):
        if hasattr(stream, "reconfigure"):
            stream.reconfigure(encoding="utf-8", errors="replace")
    p = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = p.add_subparsers(dest="command", required=True)
    s = sub.add_parser("runtime")
    s.add_argument("--epmd-port", required=True)
    s.set_defaults(fn=cmd_runtime)
    sub.add_parser("runtime-paths").set_defaults(fn=cmd_runtime_paths)
    sub.add_parser("check-path-modules").set_defaults(fn=cmd_check_path_modules)
    sub.add_parser("list-path-modules").set_defaults(fn=cmd_list_path_modules)
    s = sub.add_parser("corpus")
    s.add_argument("--filterset", required=True)
    s.add_argument("--partition", default="")
    s.set_defaults(fn=cmd_corpus)
    s = sub.add_parser("slow-cli")
    s.add_argument("--filterset", required=True)
    s.add_argument("--names", required=True)
    s.add_argument("--check-only", action="store_true")
    s.set_defaults(fn=cmd_slow_cli)
    s = sub.add_parser("fixture-readers")
    s.add_argument("--filterset", required=True)
    s.set_defaults(fn=cmd_fixture_readers)
    s = sub.add_parser("cargo-summary")
    s.add_argument("what")
    s.add_argument("done")
    s.add_argument("cargo_args", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_cargo_summary)
    s = sub.add_parser("stamp")
    s.add_argument("lang")
    s.set_defaults(fn=cmd_stamp)
    s = sub.add_parser("git-bash")
    s.add_argument("name")
    s.add_argument("script")
    s.add_argument("script_args", nargs=argparse.REMAINDER)
    s.set_defaults(fn=cmd_git_bash)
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
    args = p.parse_args(argv)
    return args.fn(args)


if __name__ == "__main__":
    sys.exit(main())
