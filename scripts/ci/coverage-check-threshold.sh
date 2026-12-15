#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Reads a CodeCoverageSummary markdown report and fails when the line coverage
# is below the leg's floor. coverage.yml's two legs share it, so the gate is
# written once. The leg's step output `<key>=<percent>` is written before the
# check exits non-zero, so publish-coverage can paint a below-floor badge red.
#
# Markdown format: **Summary** | **83%** (1212 / 1460) | **69%** (262 / 378) | 682 | ✔
# Matches both integer (83%) and decimal (83.47%) percentages. A missing report
# fails the leg: warn-and-pass once published a grey "unknown" badge for a dead
# coverage pipeline.
#
# Usage: coverage-check-threshold.sh <Label> <report.md> <output-key> <line-floor> <branch-warn>
set -euo pipefail

if [ "$#" -ne 5 ]; then
  echo "Usage: $0 <Label> <report.md> <output-key> <line-floor> <branch-warn>" >&2
  exit 2
fi

label="$1"
report="$2"
key="$3"
line_min="$4"
branch_min="$5"

if [ ! -f "$report" ]; then
  echo "❌ FAILURE: $report not found, cannot check thresholds"
  exit 1
fi

# First percentage on the Summary row is the line rate, the last is the branch rate.
percentages=$(grep -E 'Summary.*\|.*%' "$report" | grep -oE '[0-9]+(\.[0-9]+)?%\*\*' | tr -d '%*' || true)
line=$(printf '%s\n' "$percentages" | head -n 1)
branch=$(printf '%s\n' "$percentages" | tail -n 1)
line=${line:-0}
branch=${branch:-0}

echo "$label Line Coverage: ${line}%"
echo "$label Branch Coverage: ${branch}%"
if [ -n "${GITHUB_OUTPUT:-}" ]; then
  echo "${key}=${line}" >> "$GITHUB_OUTPUT"
fi

# awk, not bc: portable, no extra dependency.
below() { awk -v cov="$1" -v min="$2" 'BEGIN { exit !(cov < min + 0) }'; }

if below "$line" "$line_min"; then
  echo "❌ FAILURE: $label line coverage ${line}% is below ${line_min}% threshold"
  exit 1
fi

if below "$branch" "$branch_min"; then
  echo "⚠️ WARNING: $label branch coverage ${branch}% is below ${branch_min}% threshold"
  echo "This will become a failure in future releases"
fi

echo "✅ $label coverage thresholds met"
