#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""`just look-check`: the IDE with a real project, looked at by scripts/look (BT-7493).

Starts a workspace for a clone of beamtalk-willow without its application, and the IDE as a
release runs it, with the tests' stand-in for Claude Code. Both keep to a directory of
their own (target/look) and end with this program. Needs a finished `just build`.

Ends as look.js does: with 0 if nothing was found, 1 if something was or an exception is
needed no more, 2 if a page couldn't be looked at. 3 says that it didn't come that far.
"""

import argparse
import os
import secrets
import shutil
import signal
import subprocess
import sys
import time
import traceback
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
IDE = ROOT / "editors/liveview"
WORK = ROOT / "target/look"
PROJECT = "https://github.com/jamesc/beamtalk-willow"
BEAMTALK = ROOT / "target/debug/beamtalk"


def fail(why):
    print(f"look-check: {why}", file=sys.stderr)
    raise SystemExit(3)


def run(*command, **options):
    subprocess.run([str(c) for c in command], check=True, **options)


def fetch_project():
    """The newest beamtalk-willow; what was built of it stays for the next time."""
    folder = WORK / "beamtalk-willow"
    if not folder.is_dir():
        run("git", "clone", "--quiet", "--depth", "1", PROJECT, folder)
    else:
        # Named, as git would otherwise look for a damaged repository's next one above: this one.
        git = ["git", "--git-dir", folder / ".git", "--work-tree", folder]
        run(*git, "fetch", "--quiet", "--depth", "1", "origin", "HEAD")
        run(*git, "reset", "--quiet", "--hard", "FETCH_HEAD")
    commit = subprocess.check_output(["git", "--git-dir", folder / ".git", "rev-parse", "HEAD"], text=True).strip()
    print(f"The project is beamtalk-willow at {commit}", flush=True)
    return folder


def stand_in():
    """A folder with the stand-in for `claude` and the recording beside it."""
    folder = WORK / "agent"
    shutil.rmtree(folder, ignore_errors=True)
    folder.mkdir(parents=True)
    shutil.copy(IDE / "test/support/agent/claude", folder / "claude")
    (folder / "claude").chmod(0o755)
    shutil.copy(HERE / "conversation.json", folder / "recorded.json")
    return folder


def build_ide(env):
    def mix(*task):
        run("mix", *task, cwd=IDE, env=env)

    mix("deps.get")
    mix("assets.setup")
    mix("assets.build")
    mix("compile")
    if Path(env.get("LOOK_PLAYWRIGHT", IDE / "assets")).resolve() == (IDE / "assets").resolve():
        # After the assets: for them a release leaves out what only tests need, as Playwright.
        run("npm", "--prefix", "assets", "ci", "--no-audit", "--no-fund", cwd=IDE, env=env)
        run("npx", "--prefix", "assets", "playwright", "install", "chromium", "webkit", cwd=IDE, env=env)
    run("python3", "-I", ROOT / "scripts/ci/just_recipes.py", "liveview-agent-files", env=env)


def wait_for(what, seconds, ready):
    end = time.monotonic() + seconds
    while time.monotonic() < end:
        if found := ready():
            return found
        time.sleep(0.2)
    fail(f"{what} didn't come within {seconds} s. Logs: {WORK}")


def main():
    parser = argparse.ArgumentParser(description="Open the pages of the IDE and report what looks broken.")
    parser.add_argument("pages", nargs="*", help="names of pages (look/pages.js); all if none is given")
    parser.add_argument("--project", type=Path, help="a folder with another project")
    parser.add_argument("--out", type=Path, default=WORK / "report", help="where the report and the pictures go")
    parser.add_argument("--no-build", action="store_true", help="the IDE is built already")
    parser.add_argument("--keep", action="store_true", help="wait before ending, to look at the IDE oneself")
    for_look = ["browser", "width", "scheme", "jobs"]
    for name in for_look:
        parser.add_argument(f"--{name}", help="as for scripts/look/look.js")
    args = parser.parse_args()
    if not BEAMTALK.is_file():
        fail("no target/debug/beamtalk. Run `just build` first.")

    out = args.out.resolve()
    if out == (WORK / "report").resolve():
        shutil.rmtree(out, ignore_errors=True)
    elif out.exists() and (not out.is_dir() or any(out.iterdir())):
        fail(f"{out} is not an empty folder")

    WORK.mkdir(parents=True, exist_ok=True)
    home = WORK / "home"
    env = {
        **os.environ,
        "BEAMTALK_HOME": str(home),
        "BEAMTALK_CLI_PATH": str(BEAMTALK),
        "MIX_ENV": "prod",
        "ELIXIR_ERL_OPTIONS": os.environ.get("ELIXIR_ERL_OPTIONS", "+fnu"),
    }
    # The person's own sign-in or workspace has no place here.
    env = {k: v for k, v in env.items() if not k.startswith(("BT_OIDC_", "BT_WORKSPACE_", "BT_IDE_"))}
    if not args.no_build:
        build_ide(env)
    project = args.project.resolve() if args.project else fetch_project()
    agent = stand_in()

    stop = ["workspace", "stop", "--force"]
    subprocess.run([BEAMTALK, *stop], cwd=project, env=env, capture_output=True)
    # What an earlier run changed and said is not to be seen in this one.
    shutil.rmtree(home / "workspaces", ignore_errors=True)
    front = None
    try:
        run(BEAMTALK, "workspace", "start", "--no-application", "--idle-timeout", "7200", cwd=project, env=env)
        [workspace] = [d for d in (home / "workspaces").iterdir() if (d / "cookie").is_file()]
        port = WORK / "port"
        port.unlink(missing_ok=True)
        with open(WORK / "ide.log", "w") as log:
            front = subprocess.Popen(
                ["mix", "phx.server"],
                cwd=IDE,
                stdout=log,
                stderr=subprocess.STDOUT,
                stdin=subprocess.DEVNULL,
                start_new_session=True,
                env={
                    **env,
                    "PATH": f"{agent}{os.pathsep}{env['PATH']}",
                    "PORT": "0",
                    "BT_ATTACH_PORT_FILE": str(port),
                    "SECRET_KEY_BASE": secrets.token_hex(48),
                    "BT_IDE_AGENT": "claude",
                    "BT_WORKSPACE_NODE": f"beamtalk_workspace_{workspace.name}@localhost",
                    "BT_WORKSPACE_COOKIE_FILE": str(workspace / "cookie"),
                },
            )

        def answers():
            if front.poll() is not None:
                fail(f"the IDE ended. See {WORK / 'ide.log'}")
            if not port.is_file():
                return None
            url = f"http://localhost:{port.read_text().split()[0]}"
            try:
                urllib.request.build_opener(urllib.request.ProxyHandler({})).open(url + "/readiness", timeout=5)
                return url
            except OSError:
                return None

        url = wait_for("the IDE", 90, answers)
        look = ["node", ROOT / "scripts/look/look.js", "--pages", HERE / "pages.js", "--url", url, "--out", out]
        if args.pages:
            look += ["--only", ",".join(args.pages)]
        for name in for_look:
            if value := getattr(args, name):
                look += [f"--{name}", value]
        # The browsers come with the IDE's own Playwright.
        env.setdefault("LOOK_PLAYWRIGHT", str(IDE / "assets"))
        found = subprocess.run([str(c) for c in look], env=env).returncode
        if args.keep:
            print(f"The IDE is at {url}. Enter ends it.", flush=True)
            sys.stdin.readline()
        return found
    finally:
        if front and front.poll() is None:
            os.killpg(front.pid, signal.SIGTERM)
            try:
                front.wait(30)
            except subprocess.TimeoutExpired:
                os.killpg(front.pid, signal.SIGKILL)
                front.wait()
        subprocess.run([BEAMTALK, *stop], cwd=project, env=env, capture_output=True)


if __name__ == "__main__":
    # A run that is ended from outside, also one in the background, ends what it started.
    for sign in (signal.SIGINT, signal.SIGTERM):
        signal.signal(sign, lambda *_: fail("ended from outside"))
    try:
        sys.exit(main())
    except subprocess.CalledProcessError as error:
        fail(f"{' '.join(map(str, error.cmd))} failed")
    except Exception:  # Python's own exit code for it, 1, would say that something was found.
        traceback.print_exc()
        fail("it broke off")
