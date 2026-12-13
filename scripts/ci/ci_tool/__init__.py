# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
"""One typed home for the CI gating logic (BT-6054).

Each subcommand is a module with a `run(args) -> int` entry point; what they share
(repo root, workflow loading, file lists, output, exit codes) lives once in `core`.
"""
