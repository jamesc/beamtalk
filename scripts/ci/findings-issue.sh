#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# One GitHub issue for what a scheduled check finds: opened by the first run with findings,
# rewritten by each later one and closed by the first clean one.
#
#   findings-issue.sh TITLE CHECK true|false REPORT
#
# TITLE names the issue, CHECK the check in a sentence ("The weekly advisory scan"), and
# true says that there are findings, which stand in the file REPORT. Needs GH_TOKEN with
# `issues: write` and the variables of a GitHub Actions run.
set -euo pipefail

title="$1" check="$2" findings="$3" report="$4"
run="${GITHUB_SERVER_URL}/${GITHUB_REPOSITORY}/actions/runs/${GITHUB_RUN_ID}"
number="$(gh issue list --repo "${GITHUB_REPOSITORY}" --state open --search "\"${title}\" in:title" --json number,title \
  --jq "map(select(.title == \"${title}\")) | .[0].number // empty")"

if [ "${findings}" = "true" ]; then
  body="$(mktemp)"
  {
    echo "${check} ([run ${GITHUB_RUN_ID}](${run})) reported the following."
    echo "This issue is updated by each run and closed by the first clean one."
    echo
    # GitHub takes 65,536 characters. Cut at the end of a line, so that no code in backticks is left open;
    # a report may itself be cut inside a letter.
    python3 -Ic 'import sys; t = open(sys.argv[1], encoding="utf-8", errors="replace").read(); print(t if len(t) < 60000 else t[:t.rfind("\n", 0, 60000)] + "\n\nThe rest is in the run.")' "${report}"
  } > "${body}"
  if [ -n "${number}" ]; then
    gh issue edit "${number}" --repo "${GITHUB_REPOSITORY}" --body-file "${body}"
  else
    gh issue create --repo "${GITHUB_REPOSITORY}" --title "${title}" --body-file "${body}"
  fi
elif [ -n "${number}" ]; then
  gh issue close "${number}" --repo "${GITHUB_REPOSITORY}" --comment "${check} found nothing: ${run}"
fi
