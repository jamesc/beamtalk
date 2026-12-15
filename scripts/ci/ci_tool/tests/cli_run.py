# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""Run `bt-ci <subcommand> ...` in-process and return what it printed: the helper the command tests share."""

import contextlib
import io
import os
import sys
from typing import Any
from unittest import mock

from ci_tool import cli


def run_cli(*args: str, stdin: str | None = None, env: dict[str, str] | None = None,
            drop_env: tuple[str, ...] = ()) -> dict[str, Any]:
    """Return {"exit", "stdout", "stderr"} of `cli.main(args)`; `env` is added to and `drop_env` removed from os.environ."""
    out, err = io.StringIO(), io.StringIO()
    environ = {k: v for k, v in os.environ.items() if k not in drop_env}
    environ.update(env or {})
    patches = [mock.patch.dict(os.environ, environ, clear=True)]
    if stdin is not None:
        patches.append(mock.patch.object(sys, "stdin", io.StringIO(stdin)))
    with contextlib.ExitStack() as stack:
        for p in patches:
            stack.enter_context(p)
        stack.enter_context(contextlib.redirect_stdout(out))
        stack.enter_context(contextlib.redirect_stderr(err))
        try:
            code = cli.main(list(args))
        except SystemExit as e:
            code = e.code
    return {"exit": code, "stdout": out.getvalue(), "stderr": err.getvalue()}
