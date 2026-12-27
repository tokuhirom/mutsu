#!/usr/bin/env bash
# Report a red CI run on `main` in the `ci:main` issue: open it, or comment when
# the run fails a set of jobs that the issue does not name yet.
#
# Usage: report-main-ci.sh RUN_ID RUN_URL HEAD_SHA
# Needs GH_TOKEN (actions: read, issues: write) and GH_REPO.
# Callers: ci-main-report.yml (runs GitHub's cron started) and
# ci-main-hourly.yml (runs that workflow started).
set -euo pipefail
RUN_ID=$1 RUN_URL=$2 HEAD_SHA=$3
# The names of the jobs that failed, in the order the run lists them.
failed=$(gh api --paginate "repos/${GH_REPO}/actions/runs/${RUN_ID}/jobs?per_page=100" \
  --jq '.jobs[] | select(.conclusion == "failure") | .name' | tr '\n' ' ')
line="Failed: ${failed% }"
body="CI on \`main\` failed at \`${HEAD_SHA::12}\`: ${RUN_URL}

${line}"
gh label create ci:main --color B60205 \
  --description "Hourly CI failure on main (ci.yml)" 2>/dev/null || true
existing=$(gh issue list --label ci:main --state open --json number --jq '.[0].number // empty')
if [ -z "$existing" ]; then
  gh issue create --label ci:main --title "CI on main is red" --body "$body"
elif ! gh issue view "$existing" --json body,comments \
       --jq '[.body, (.comments[].body)] | join("\n")' | grep -qxF "$line"; then
  gh issue comment "$existing" --body "$body"
fi
