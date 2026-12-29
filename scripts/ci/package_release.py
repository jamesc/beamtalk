#!/usr/bin/env python3
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Package release automation (BT-6218): the logic behind package-release.yml.

A package repo calls the reusable workflow on a push to main that touches
`beamtalk.toml`. This script holds every decision the workflow makes, so it is
tested instead of living in YAML:

  detect    did `[package] version` change since a base commit?
  check     is the version publishable (X.Y.Z), are the addresses plain https,
            and is the tag still free?
  registry  add the version to `packages/<name>.toml` in a registry checkout.
  warnings  what `beamtalk publish --dry-run` warns about, as annotations (BT-7241).
  notes     the release body: the `## <version>` section of CHANGELOG.md (BT-6384).

The registry entry is the one `beamtalk publish` writes (`render_*` in
crates/beamtalk-cli/src/commands/publish.rs). Python and Rust cannot share the
code, so both render the cases in
scripts/ci/fixtures/package-release/registry-entry-cases.json and a test on
each side fails if the output drifts. web-address-cases.toml does the same for
the check of `repository` and `documentation`.

Nothing here pushes. `--dry-run` also leaves the registry checkout untouched.
"""
import argparse
import difflib
import json
import os
import re
import subprocess
import sys
import tomllib
from pathlib import Path

EXACT_VERSION = re.compile(r"[0-9]+\.[0-9]+\.[0-9]+")
# The name becomes a file name in the registry, so keep it a plain identifier.
PACKAGE_NAME = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]*")
# Keys of `[package]` that a release's `[[versions]]` block repeats, in order.
OPTIONAL_KEYS = ("min-beamtalk", "repository", "documentation")
# The keys of `[package]` that are addresses for people.
WEB_ADDRESS_KEYS = ("repository", "documentation")
# The characters of RFC 3986, and `%`.
URL_TEXT = re.compile(r"[A-Za-z0-9._~:/?#\[\]@!$&'()*+,;=%-]*")
HOST_LABEL = re.compile(r"[A-Za-z0-9]([A-Za-z0-9-]*[A-Za-z0-9])?")
PORT = re.compile(r"[0-9]+")
ZERO_SHA = "0" * 40


class ReleaseError(Exception):
    """A refusal the workflow should report as an error annotation."""


def escape_toml_string(s):
    """Mirror of `escape_toml_string` in commands/toml_utils.rs."""
    out = []
    for c in s:
        if c == "\\":
            out.append("\\\\")
        elif c == '"':
            out.append('\\"')
        elif c == "\n":
            out.append("\\n")
        elif c == "\r":
            out.append("\\r")
        elif c == "\t":
            out.append("\\t")
        elif ord(c) < 0x20 or ord(c) == 0x7F:
            out.append("\\u%04X" % ord(c))
        else:
            out.append(c)
    return "".join(out)


def render_version_block(version, git_url, tag, optional=None):
    """`optional`: the keys of `OPTIONAL_KEYS` that the release has."""
    block = (
        "[[versions]]\n"
        f'version = "{escape_toml_string(version)}"\n'
        f'git = "{escape_toml_string(git_url)}"\n'
        f'tag = "{escape_toml_string(tag)}"\n'
    )
    for key in OPTIONAL_KEYS:
        value = (optional or {}).get(key)
        if value:
            block += f'{key} = "{escape_toml_string(value)}"\n'
    return block


def render_new_entry(name, description, licenses, version, git_url, tag, optional=None):
    out = f'name = "{escape_toml_string(name)}"\n'
    if description is not None:
        out += f'description = "{escape_toml_string(description)}"\n'
    if licenses:
        items = ", ".join(f'"{escape_toml_string(item)}"' for item in licenses)
        out += f"licenses = [{items}]\n"
    return out + "\n" + render_version_block(version, git_url, tag, optional)


def append_version_block(existing, version, git_url, tag, optional=None):
    return existing.rstrip() + "\n\n" + render_version_block(version, git_url, tag, optional)


def read_package(manifest_text):
    """The `[package]` table of a beamtalk.toml, or a ReleaseError."""
    try:
        package = tomllib.loads(manifest_text).get("package")
    except tomllib.TOMLDecodeError as e:
        raise ReleaseError(f"beamtalk.toml does not parse: {e}")
    if not isinstance(package, dict):
        raise ReleaseError("beamtalk.toml has no [package] table")
    return package


def exact_version(package):
    version = package.get("version")
    if not isinstance(version, str) or not EXACT_VERSION.fullmatch(version):
        raise ReleaseError(
            f"beamtalk.toml has no X.Y.Z [package] version (found {version!r})"
        )
    return version


def package_name(package):
    name = package.get("name")
    if not isinstance(name, str) or not PACKAGE_NAME.fullmatch(name):
        raise ReleaseError(f"beamtalk.toml [package] name is not a plain identifier (found {name!r})")
    return name


def web_address_problem(address):
    """Why a manifest with `address` is refused, None if it is fine.

    Same rule as `validate_web_address` in beamtalk-package.
    """
    if not isinstance(address, str):
        return "it is not a string"
    if not address.startswith("https://"):
        return "it does not start with https://"
    if not URL_TEXT.fullmatch(address):
        return "it has a character that a URL cannot have"
    authority = re.split(r"[/?#]", address[len("https://"):], maxsplit=1)[0]
    if "@" in authority:
        return "it has a user name or password in it"
    host, colon, port = authority.partition(":")
    port_ok = not colon or (PORT.fullmatch(port) and 0 < int(port) < 65536)
    if not port_ok or not all(HOST_LABEL.fullmatch(label) for label in host.split(".")):
        return "it has no valid host name"
    return None


def check_web_addresses(package):
    """Refuse a bad address. The message leaves it out: it can hold a password."""
    for key in WEB_ADDRESS_KEYS:
        problem = web_address_problem(package[key]) if key in package else None
        if problem:
            raise ReleaseError(
                f"beamtalk.toml [package] {key} is not a plain https address: {problem}"
            )


def version_listed(entry_text, version):
    entry = tomllib.loads(entry_text)
    return any(v.get("version") == version for v in entry.get("versions", []))


def plan_entry(existing_text, package, git_url):
    """(new content, listed): `listed` means the version is already in the entry
    and the content is unchanged."""
    name = package_name(package)
    version = exact_version(package)
    tag = f"v{version}"
    if existing_text is not None:
        try:
            listed = version_listed(existing_text, version)
        except tomllib.TOMLDecodeError as e:
            raise ReleaseError(f"packages/{name}.toml does not parse: {e}")
        if listed:
            return existing_text, True
        check_web_addresses(package)
        return append_version_block(
            existing_text, version, git_url, tag, package
        ), False
    check_web_addresses(package)
    licenses = package.get("licenses") or []
    return render_new_entry(
        name, package.get("description"), licenses, version, git_url, tag,
        package,
    ), False


def manifest_version_at(rev, manifest="beamtalk.toml"):
    """The version in `manifest` at `rev`, None if the file or key is absent."""
    done = subprocess.run(
        ["git", "show", f"{rev}:{manifest}"], capture_output=True, text=True
    )
    if done.returncode != 0:
        return None
    try:
        version = tomllib.loads(done.stdout).get("package", {}).get("version")
    except tomllib.TOMLDecodeError:
        return None
    return version if isinstance(version, str) else None


def base_revision(before):
    """The commit to compare against: the push's `before`, else HEAD's parent."""
    if before and before != ZERO_SHA:
        known = subprocess.run(
            ["git", "cat-file", "-e", f"{before}^{{commit}}"], capture_output=True
        )
        if known.returncode == 0:
            return before
    parent = subprocess.run(
        ["git", "rev-parse", "--verify", "-q", "HEAD^"], capture_output=True, text=True
    )
    return parent.stdout.strip() if parent.returncode == 0 else None


def set_output(key, value):
    line = f"{key}={value}"
    path = os.environ.get("GITHUB_OUTPUT")
    if path:
        with open(path, "a") as f:
            f.write(line + "\n")
    print(line)


def cmd_detect(args):
    current = read_package(Path(args.manifest).read_text()).get("version")
    base = base_revision(args.before)
    previous = manifest_version_at(base) if base else None
    changed = current != previous
    set_output("changed", str(changed).lower())
    print(f"version {previous!r} -> {current!r}: {'changed' if changed else 'unchanged'}")
    return 0


def tag_commit(repository, tag):
    """The object SHA `tag` points at in `repository`, None if it does not exist."""
    done = subprocess.run(
        ["gh", "api", f"repos/{repository}/git/ref/tags/{tag}", "--jq", ".object.sha"],
        capture_output=True, text=True,
    )
    if done.returncode == 0:
        return done.stdout.strip() or None
    if "Not Found" in done.stderr or "HTTP 404" in done.stderr:
        return None
    raise ReleaseError(f"could not look up tag {tag} in {repository}: {done.stderr.strip()}")


def cmd_check(args):
    package = read_package(Path(args.manifest).read_text())
    version = exact_version(package)
    name = package_name(package)
    check_web_addresses(package)
    tag = f"v{version}"
    tag_sha = tag_commit(args.repository, tag) if args.repository and not args.tag_exists else None
    exists = args.tag_exists or tag_sha is not None
    resumed = False
    if exists:
        # A re-run after the registry step failed: the tag is already on the
        # commit being released, so skip tagging and carry on to the registry.
        # Off by default, so a repeated or stale release still refuses.
        if args.resume and args.head_sha and tag_sha == args.head_sha:
            resumed = True
        else:
            hint = "" if args.resume else " (to finish a release whose registry step failed, re-run with resume)"
            raise ReleaseError(
                f"{tag} already exists; bump the version in beamtalk.toml first{hint}"
            )
    set_output("name", name)
    set_output("version", version)
    set_output("tag", tag)
    set_output("tag_exists", str(resumed).lower())
    if resumed:
        print(f"{tag} already exists at {args.head_sha}; resuming at the registry step")
    elif args.dry_run:
        print(f"DRY RUN: would create tag {tag} and a GitHub release")
    return 0


def changelog_section(text, version):
    """The body of the `## <version>` section of a changelog, None if absent or empty.

    The heading must read exactly `## <version>` (no `v`), so `0.1.1` never
    matches `## 0.1.10`. The body runs to the next `## ` heading (or the end of
    the file), excluding the heading line, and is stripped. A `## ` line inside
    a fenced code block is not a heading.
    """
    body = None
    fence = None
    for line in text.splitlines():
        marker = re.match(r"\s*(```+|~~~+)", line)
        if marker:
            kind = marker.group(1)[0]
            if fence is None:
                fence = kind
            elif fence == kind:
                fence = None
        if fence is None and not marker and line.startswith("## "):
            if body is not None:
                break
            if line.rstrip() == f"## {version}":
                body = []
            continue
        if body is not None:
            body.append(line)
    if body is None:
        return None
    return "\n".join(body).strip() or None


def cmd_notes(args):
    version = args.version
    path = Path(args.changelog)
    section = changelog_section(path.read_text(), version) if path.exists() else None
    if section is None:
        set_output("source", "generated")
        print(f"::notice::[package] no `## {version}` section in {path}; using generated release notes")
        return 0
    Path(args.out).write_text(section + "\n")
    set_output("source", "changelog")
    set_output("notes_file", args.out)
    if args.dry_run:
        print(f"DRY RUN: the release notes would be the `## {version}` section of {path}:")
        print(section)
    return 0


def cmd_registry(args):
    package = read_package(Path(args.manifest).read_text())
    name = package_name(package)
    version = exact_version(package)
    git_url = f"https://github.com/{args.repository}.git"
    entry_path = Path(args.registry_dir) / "packages" / f"{name}.toml"
    existing = entry_path.read_text() if entry_path.exists() else None
    content, listed = plan_entry(existing, package, git_url)
    if listed:
        set_output("changed", "false")
        print(f"{name} {version} is already listed in packages/{name}.toml; no registry PR")
        return 0
    set_output("changed", "true")
    if args.dry_run:
        print(f"DRY RUN: would write packages/{name}.toml ({'update' if existing else 'new file'}):")
        diff = difflib.unified_diff(
            (existing or "").splitlines(keepends=True),
            content.splitlines(keepends=True),
            fromfile=f"a/packages/{name}.toml" if existing else "/dev/null",
            tofile=f"b/packages/{name}.toml",
        )
        sys.stdout.writelines(diff)
        return 0
    entry_path.parent.mkdir(parents=True, exist_ok=True)
    entry_path.write_text(content)
    print(f"wrote packages/{name}.toml")
    return 0


def annotate(message):
    """Print `message` as a warning annotation of the run."""
    escaped = message.replace("%", "%25").replace("\r", "%0D").replace("\n", "%0A")
    print(f"::warning title=beamtalk publish::{escaped}")


def cmd_warnings(args):
    """Show the warnings; never fail, since none of them stops a release."""
    env = dict(os.environ)
    # `publish` asks for an identity for the registry commit, also in a dry run.
    identity = {"user.name": "package-release", "user.email": "package-release@example.invalid"}
    env["GIT_CONFIG_COUNT"] = str(len(identity))
    for i, (key, value) in enumerate(identity.items()):
        env[f"GIT_CONFIG_KEY_{i}"] = key
        env[f"GIT_CONFIG_VALUE_{i}"] = value
    try:
        done = subprocess.run(
            [args.beamtalk, "publish", "--dry-run"],
            capture_output=True, text=True, env=env, timeout=120,
        )
    except (OSError, subprocess.TimeoutExpired) as e:
        annotate(f"The checks of `beamtalk publish` did not run: {e}")
        return 0
    prefix = "warning: "
    found = [line[len(prefix):] for line in done.stderr.splitlines() if line.startswith(prefix)]
    for message in found:
        annotate(message)
    if done.returncode != 0:
        annotate(f"The checks of `beamtalk publish` did not run: {done.stderr.strip()}")
    elif not found:
        print("`beamtalk publish` has no warnings")
    return 0


def main(argv=None):
    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    sub = p.add_subparsers(dest="cmd", required=True)

    d = sub.add_parser("detect", help="did [package] version change since --before?")
    d.add_argument("--manifest", default="beamtalk.toml")
    d.add_argument("--before", default="", help="the push's before SHA")
    d.set_defaults(fn=cmd_detect)

    c = sub.add_parser("check", help="validate the version and that the tag is free")
    c.add_argument("--manifest", default="beamtalk.toml")
    c.add_argument("--tag-exists", action="store_true", help="the tag is known to exist")
    c.add_argument("--repository", help="owner/name; look the tag up with `gh api`")
    c.add_argument("--dry-run", action="store_true")
    c.add_argument("--resume", action="store_true", help="accept a tag that is already on --head-sha")
    c.add_argument("--head-sha", default="", help="the commit being released")
    c.set_defaults(fn=cmd_check)

    n = sub.add_parser("notes", help="extract the `## <version>` section of CHANGELOG.md")
    n.add_argument("--version", required=True, help="the version, without the v")
    n.add_argument("--changelog", default="CHANGELOG.md")
    n.add_argument("--out", required=True, help="where to write the notes")
    n.add_argument("--dry-run", action="store_true")
    n.set_defaults(fn=cmd_notes)

    w = sub.add_parser("warnings", help="show what `beamtalk publish --dry-run` warns about")
    w.add_argument("--beamtalk", default="beamtalk", help="the program to run")
    w.set_defaults(fn=cmd_warnings)

    r = sub.add_parser("registry", help="add the version to packages/<name>.toml")
    r.add_argument("--manifest", default="beamtalk.toml")
    r.add_argument("--repository", required=True, help="owner/name of the package repo")
    r.add_argument("--registry-dir", required=True)
    r.add_argument("--dry-run", action="store_true")
    r.set_defaults(fn=cmd_registry)

    args = p.parse_args(argv)
    try:
        return args.fn(args)
    except ReleaseError as e:
        print(f"::error::{e}")
        return 1


if __name__ == "__main__":
    sys.exit(main())
