# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Format generated `.bt` files with `beamtalk fmt` (BT-6334).

The checked-in fixtures are the formatted form (`just fmt-beamtalk` rewrites
every `.bt` under stdlib/), so a generator must write that form, or
`just check-generated` sees a difference on every run. Shared by the
generators in scripts/gen-*.py; a missing binary is an error, never a silent
skip, because unformatted output would be committed without notice.
"""
import os
import pathlib
import subprocess
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent


def beamtalk_binary():
    return pathlib.Path(os.environ.get("BEAMTALK_BIN") or ROOT / "target/debug/beamtalk")


def format_files(paths):
    binary = beamtalk_binary()
    if not binary.is_file():
        sys.exit(f"{binary} not built; run `cargo build --bin beamtalk` (or set BEAMTALK_BIN)")
    subprocess.run([str(binary), "fmt", *map(str, paths)], check=True)
