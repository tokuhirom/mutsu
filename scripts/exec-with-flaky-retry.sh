# Sourced by the per-file t/ wrappers (run-t-test.sh, run-t-ast-eval.sh).
#
# exec_with_flaky_retry <test-path> <command> [args...]
#
# Replaces the shell with the command, through scripts/flaky-retry.sh when the
# quarantine ledger mentions the file. Going through it for every file starts a
# second bash per test, and only a handful of the 15,000+ files are listed.
#
# The match here is a plain substring, so it can only err towards
# flaky-retry.sh, which reads the ledger properly and decides.
exec_with_flaky_retry() {
  local ledger=
  IFS= read -r -d '' ledger 2>/dev/null <"${FLAKY_LIST:-flaky-tests.txt}"
  if [[ "$ledger" == *"$1"* ]]; then
    exec scripts/flaky-retry.sh "$@"
  fi
  shift
  exec "$@"
}
