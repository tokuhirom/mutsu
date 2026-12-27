#!/usr/bin/env bash
# Profile-guided release build of mutsu (#19644, ADR-19644).
#
#   scripts/pgo-build.sh [--target TRIPLE] [--] [cargo build args...]
#
# e.g. scripts/pgo-build.sh --target x86_64-unknown-linux-gnu -- --bin mutsu --bin mzef
#
# Three steps, all under the target dir cargo already uses:
#
#  1. build an instrumented `mutsu` (-Cprofile-generate) into
#     $CARGO_TARGET_DIR/pgo-gen, a separate target dir so the instrumented
#     artifacts never mix with the shipped ones;
#  2. run the TRAINING CORPUS under it (below), then the module-workload
#     corpus (ADR-22730 D1, step 2b), and merge the raw profiles with
#     the llvm-profdata of the active toolchain's own LLVM (the `llvm-tools`
#     rustup component: a profile is only readable by the LLVM that wrote it,
#     so a system llvm-profdata is never used);
#  3. build the requested binaries with -Cprofile-use.
#
# Why: mutsu's dispatch-heavy paths are bound by instruction fetch, not by the
# instruction count (#19644): ~7% of executed instructions miss L1i, against
# ~0.8% for rakudo. PGO lays hot blocks out contiguously and moves cold ones out
# of line. Measured locally: -20% to -43% wall time on the dispatch/parse-heavy
# benchmarks, ±0 on the ones that were not fetch-bound.
#
# TRAINING CORPUS: roughly one in eight tracked `t/**/*.t` files, chosen by a
# stable hash of each path and run through
# the instrumented binary with a 60 s limit per file. It deliberately does NOT
# include benchmarks/: the bench CI measures those files, and a profile trained
# on them would flatter exactly the numbers used to judge the change. A test
# file's pass/fail is irrelevant here (only the executed paths matter), so
# failures are counted and reported -- unless more than half fail, which means
# the corpus did not really run and the profile would be worthless, so the
# build stops. PGO_SAMPLE=N changes the
# sampling step.
#
# CROSS TARGETS: a profile can only be collected by running the instrumented
# binary, so when --target names a triple the host cannot run, the script
# builds WITHOUT PGO and says so with a `::warning::` (on CI) instead of
# failing: every release target must still build. PGO=0 forces that path.
#
# PGO changes code layout and inlining only. It does not touch the panic
# strategy, PIE, RELRO, stack protection or any other hardening setting; the
# final build is otherwise the plain `cargo build --release`.
set -euo pipefail

TARGET=""
while [ $# -gt 0 ]; do
    case "$1" in
        --target) TARGET=$2; shift 2 ;;
        --) shift; break ;;
        *) break ;;
    esac
done

HOST=$(rustc -vV | sed -n 's/^host: //p')
# Without --target cargo writes to target/release/, with it to
# target/<triple>/release/: keep whichever layout the caller asked for.
TARGET_ARGS=()
GEN_SUBDIR=release
if [ -n "$TARGET" ]; then
    TARGET_ARGS=(--target "$TARGET")
    GEN_SUBDIR="$TARGET/release"
fi
TARGET=${TARGET:-$HOST}
TARGET_DIR=${CARGO_TARGET_DIR:-target}
# Absolute: the profile paths are baked into the instrumented binary and read
# by rustc from other working directories.
case "$TARGET_DIR" in /*) ;; *) TARGET_DIR="$PWD/$TARGET_DIR" ;; esac
GEN_DIR="$TARGET_DIR/pgo-gen"
PROF_DIR="$TARGET_DIR/pgo-profiles"
PROFDATA_FILE="$TARGET_DIR/pgo.profdata"

note() { echo "pgo-build: $*" >&2; }
warn() {
    if [ -n "${GITHUB_ACTIONS:-}" ]; then echo "::warning title=PGO skipped::$*"; fi
    note "WARNING: $*"
}

plain_build() {
    cargo build --release ${TARGET_ARGS[@]+"${TARGET_ARGS[@]}"} "$@"
}

if [ "${PGO:-1}" = 0 ]; then
    note "PGO=0: plain release build"
    plain_build "$@"
    exit 0
fi
if [ "$TARGET" != "$HOST" ]; then
    warn "target $TARGET is not the host ($HOST): the instrumented binary cannot run here, building $TARGET without PGO"
    plain_build "$@"
    exit 0
fi

PROFDATA="$(rustc --print sysroot)/lib/rustlib/$HOST/bin/llvm-profdata"
if [ ! -x "$PROFDATA" ]; then
    # Fail rather than fall back: a silently unoptimized binary would read as
    # a perf regression in the bench series.
    note "no $PROFDATA; install the toolchain's llvm-tools component (rustup component add llvm-tools)"
    exit 1
fi

# 1. Instrumented build. RUSTFLAGS from the caller are kept (appended to).
start=$(date +%s)
note "1/3 instrumented build ($GEN_DIR)"
CARGO_TARGET_DIR="$GEN_DIR" \
    RUSTFLAGS="${RUSTFLAGS:-} -Cprofile-generate=$PROF_DIR" \
    cargo build --release ${TARGET_ARGS[@]+"${TARGET_ARGS[@]}"} --bin mutsu
GEN_BIN="$GEN_DIR/$GEN_SUBDIR/mutsu"
t1=$(date +%s)

# 2. Training. `%4m` merges every process's counters online into a pool of four
# files per binary (with locking), so thousands of test processes, and the
# mutsu processes they spawn, do not leave thousands of profiles on disk.
rm -rf "$PROF_DIR" "$PROFDATA_FILE"
mkdir -p "$PROF_DIR"
step=${PGO_SAMPLE:-8}
corpus=$(git ls-files -z 't/*.t' | python3 scripts/pgo-corpus.py "$step")
count=$(printf '%s\n' "$corpus" | grep -c . || true)
jobs=$(getconf _NPROCESSORS_ONLN)
# A per-file time limit, so one hanging test cannot stall the release. GNU
# `timeout` is not on a stock macOS runner, hence the fallbacks; perl's alarm
# survives the exec, so it limits the binary itself.
if command -v timeout >/dev/null 2>&1; then
    LIMIT="timeout 60"
elif command -v gtimeout >/dev/null 2>&1; then
    LIMIT="gtimeout 60"
else
    LIMIT="perl -e 'alarm 60; exec @ARGV or die' --"
fi
note "2/3 training on $count files (path hash modulo $step) with $jobs jobs"
# The instrumented binary sits in pgo-gen/, where none of its exe-relative
# bundle locations (crates/mutsu-syntax/src/bundle_paths.rs) reach the checkout's `modules/`, so
# `use Test` would fail in every file and the profile would cover nothing but
# a compile error. Name the bundle explicitly.
fails=$(printf '%s\n' "$corpus" \
    | LLVM_PROFILE_FILE="$PROF_DIR/mutsu-%4m.profraw" GEN_BIN="$GEN_BIN" LIMIT="$LIMIT" \
      MUTSU_BUNDLE_DIR="$PWD/modules" \
      xargs -P "$jobs" -I{} sh -c 'eval "$LIMIT \"\$GEN_BIN\" \"\$1\"" </dev/null >/dev/null 2>&1 || echo "$1"' _ {} \
    | grep -c . || true)
note "training done: $fails of $count files did not pass (irrelevant to the profile, reported for scale)"
# Guard against a corpus that ran nothing real (the failure mode above): a
# profile of compile errors would silently ship an unoptimized binary.
if [ "$count" -gt 0 ] && [ $((fails * 2)) -gt "$count" ]; then
    note "more than half of the training corpus failed; refusing to build with this profile"
    exit 1
fi

# 2b. The module-workload corpus (ADR-22730 D1): the test suites of the pinned
# distributions in scripts/pgo-workloads.txt, run from each distribution's root
# with its dependency closure on -I. The `t/` sample above weights startup,
# parsing and compilation; these run module code long enough for steady-state
# dispatch to count. None of them is loaded by a benchmark (the held-out check
# in `make checks`), and the tarballs are pinned by sha256 in
# scripts/pgo-workloads.lock.json. They are third-party code, so they run in
# the ecosystem sweep's bwrap sandbox (no network, read-only filesystem except
# their own tree and the profile directory); where bwrap does not work the
# corpus is skipped with a warning (exit 3), since the build job must not run
# unaudited code with write access to the tree it is about to ship.
# PGO_WORKLOADS=0 skips this corpus.
if [ "${PGO_WORKLOADS:-1}" != 0 ]; then
    t_w=$(date +%s)
    note "2b/3 training on the module-workload corpus with $jobs jobs"
    set +e
    LLVM_PROFILE_FILE="$PROF_DIR/mutsu-%4m.profraw" MUTSU_BUNDLE_DIR="$PWD/modules" \
        python3 scripts/pgo-workloads.py run --bin "$GEN_BIN" \
        --dir "$TARGET_DIR/pgo-workloads" --profile-dir "$PROF_DIR" --jobs "$jobs"
    rc=$?
    set -e
    case $rc in
        0) note "module workloads took $(( $(date +%s) - t_w ))s" ;;
        3) warn "no working bwrap sandbox: PGO trained on t/ only, without the module-workload corpus" ;;
        *) note "the module-workload corpus failed; refusing to build with this profile"; exit 1 ;;
    esac
fi
"$PROFDATA" merge -o "$PROFDATA_FILE" "$PROF_DIR"/*.profraw
rm -rf "$PROF_DIR"
t2=$(date +%s)

# 3. Optimized build of what the caller asked for.
note "3/3 profile-guided build"
# `full`: the shipped binary also gets the slower part of the startup text layout
# (crates/mutsu-cli/build.rs).
MUTSU_STARTUP_LAYOUT="${MUTSU_STARTUP_LAYOUT:-full}" \
    RUSTFLAGS="${RUSTFLAGS:-} -Cprofile-use=$PROFDATA_FILE" plain_build "$@"
t3=$(date +%s)
# A stale startup text layout costs every start ~1 ms and nothing else shows it.
if [ "$HOST" = x86_64-unknown-linux-gnu ] && [ -x "$TARGET_DIR/$GEN_SUBDIR/mutsu" ] &&
    ! python3 scripts/gen-startup-layout.py --check --min-share 0.6 \
        --binary "$TARGET_DIR/$GEN_SUBDIR/mutsu" >&2; then
    if [ -n "${GITHUB_ACTIONS:-}" ]; then
        echo "::warning title=startup layout is stale::run scripts/gen-startup-layout.py (#19197)"
    fi
    note "WARNING: linker/startup-text.list is stale; run scripts/gen-startup-layout.py"
fi
note "timings: instrumented build $((t1 - start))s, training $((t2 - t1))s, optimized build $((t3 - t2))s"
