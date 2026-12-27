#!/bin/bash
# Wrapper for running a single t/ test with a per-file timeout and the flaky
# quarantine retry. The roast suite has had `scripts/run-roast-test.sh` for a
# while; this is the t/ counterpart, so both suites go through one retry engine.
#
# Used via: prove -r -e 'scripts/run-t-test.sh' t/   (-r: t/ is a nested tree,
# see docs/t-directory-layout.md)
#
# Usage: scripts/run-t-test.sh <test-file>
#
#   MUTSU_BIN        interpreter to run (default target/debug/mutsu)
#   MUTSU_T_TIMEOUT  per-file timeout in seconds (default 30)

MUTSU_BIN="${MUTSU_BIN:-target/debug/mutsu}"
MUTSU_T_TIMEOUT="${MUTSU_T_TIMEOUT:-30}"

# Integer multiplier on MUTSU_T_TIMEOUT for a file whose own work is
# deterministically heavy, the t/ counterpart of run-roast-test.sh's
# `per_file_timeout`. A multiplier rather than a fixed budget, because each
# caller sets its base for its binary (30 by default, 60 for the release
# `make test`, 90 for the debug CI jobs), and a heavy file is heavy under all
# of them. Only for a file whose cost is measured and understood; a slow file
# whose cost is a defect gets fixed, not a bigger budget
# (docs/flaky-test-policy.md 3).
# Sets `timeout_scale` instead of printing it: `$(...)` forks, once for each of
# more than 15,000 files.
timeout_scale=1
set_timeout_scale() {
  case "$1" in
    t/collections/lazy-seq/lazy-generator-scan-strict-force.t)
      # Its first assertion strict-forces an endpoint-less closure sequence,
      # which drives the generator for the full 1_000_000-element bounded
      # attempt (CLOSURE_SEQ_EAGER_CAP, the same cap the map/grep pipe force
      # uses) before answering X::Cannot::Lazy. Measured: 1.6s on a release
      # binary, 25s on an opt-level-0 debug binary (the 1M generator calls are
      # 20.5s of it); every other X::Cannot::Lazy test in t/ runs under 1s.
      # Under `prove -j4` on a 4-core runner the stress jobs' 90s debug budget
      # timed it out with 0 tests reported (#11090).
      timeout_scale=3
      ;;
    t/concurrency/concurrent-attr-hash-writes-do-not-corrupt.t|\
    t/concurrency/concurrent-param-hash-reader-families.t)
      # Deliberate hammer tests: 3-8 threads x 300-6000 iterations over one
      # shared container. Measured on an opt-level-0 debug binary, alone on
      # an idle 4-core box: 49-63s for attr-hash-writes (JIT/GC stress) and
      # 27-29s for param-hash-reader-families; 3-6s on a release binary. Under
      # the nightly stress jobs' `prove -j4` with a 90s base attr-hash-writes
      # ran out of budget (exit 124, "planned 8 ran 5") while every
      # reported assertion was ok and no crash report was written (#13344).
      # The hash twin (param-hash-reader-families) measured 27-29s alone on
      # a debug binary with the JIT forced hot and hit the same wall in the
      # nightly (exit 124, "planned 32 ran 29", no crash report; #13515).
      # The work is the point of the test, so the budget scales (x3).
      timeout_scale=3
      ;;
    t/concurrency/cro-client-repeated-await-response-lexical.t)
      # Pins a real Cro::HTTP client/server round trip, so the file first has
      # to load the vendored Cro::HTTP stack. Measured on an opt-level-0 debug
      # binary, alone on an idle box: 72s for the file, of which 53s is just
      # `use Cro::HTTP::Router; use Cro::HTTP::Server; use Cro::HTTP::Client`
      # (module compilation, not the test's own work). Under the nightly jit
      # stress job's `prove -j4` with a 90s base it ran out of budget (exit
      # 124, no plan) with every other file green and no crash report (#15723).
      # The file passes 3/3 runs with the JIT forced hot, so this is budget,
      # not a JIT defect. The scale is a stopgap for debug-build module load
      # cost.
      timeout_scale=3
      ;;
  esac
}

test_file="$1"
set_timeout_scale "$test_file"
file_timeout=$((MUTSU_T_TIMEOUT * timeout_scale))

source scripts/exec-with-flaky-retry.sh
exec_with_flaky_retry "$test_file" \
  timeout "$file_timeout" "$MUTSU_BIN" "$test_file"
