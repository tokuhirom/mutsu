#!/bin/bash
# Run the t/ files that use EVAL twice, with the lane for units that only read
# and with MUTSU_EVAL_LANE=off, and report every file whose result differs
# (ADR-23291 A1.6). A file that fails both ways is not this check's business:
# CI's own t/ run reports it.
#
# Usage: scripts/eval-lane-compare.sh [-j JOBS] [FILE...]   (default: all of t/)
#
#   MUTSU_BIN        interpreter to run (default target/debug/mutsu)
#   MUTSU_T_TIMEOUT  per-file timeout, as in scripts/run-t-test.sh
set -euo pipefail

jobs=4
if [ "${1:-}" = "-j" ]; then
  jobs="$2"
  shift 2
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

if [ $# -gt 0 ]; then
  printf '%s\n' "$@" >"$work/files"
else
  # The Test functions here evaluate a string argument.
  grep -rlE '\bEVAL\b|\bthrows-like\b|\beval-(lives|dies)-ok\b' t --include='*.t' | sort >"$work/files"
fi

# The files prove calls failed, one per line.
failures() {
  MUTSU_EVAL_LANE="$1" prove -j"$jobs" --merge -e 'scripts/run-t-test.sh' - \
    <"$work/files" >"$work/$1.log" 2>&1 || true
  if ! grep -qE '^(All tests successful|Files=)' "$work/$1.log"; then
    echo "eval-lane-compare: prove did not finish with MUTSU_EVAL_LANE=$1" >&2
    tail -20 "$work/$1.log" >&2
    exit 2
  fi
  sed -nE 's/^(t\/.*\.t) +\(Wstat.*/\1/p' "$work/$1.log" | sort
}

failures on >"$work/on"
failures off >"$work/off"

echo "$(wc -l <"$work/files") files; failing with the lane: $(wc -l <"$work/on"), without: $(wc -l <"$work/off")"
only_on="$(comm -23 "$work/on" "$work/off")"
only_off="$(comm -13 "$work/on" "$work/off")"
[ -z "$only_on" ] || printf 'fails only with the lane:\n%s\n' "$only_on"
[ -z "$only_off" ] || printf 'fails only without the lane:\n%s\n' "$only_off"
[ -z "$only_on$only_off" ]
