#!/usr/bin/env bash
# Deterministic benchmark metrics: simulated instruction counts and heap
# allocation counts (issues #8085, #8959).
#
# Prints one TSV row per benchmark to stdout:
#
#   benchmark  instructions  allocations
#
# Usage:
#
#   scripts/bench-det.sh                        # the whole benchmarks/ suite (CI)
#   scripts/bench-det.sh benchmarks/bench-hash.raku [more.raku ...]
#
# WHY THIS EXISTS, and why it is not a replacement for scripts/bench-ci.sh.
#
# The wall-clock series (`wall/` on bench-data) has a measured noise floor of
# 16-33% (median |change| between consecutive recorded main commits, all 48
# series; p90 29-96%). Its own regression alarm fires at 1.5x, which is INSIDE
# that p90 for most rows: it rings on noise and stays silent through a genuine
# 30% regression. That is how the ~46x element-store defect of #8069 stayed
# invisible for as long as it did.
#
# `valgrind --tool=callgrind` counts executed instructions by SIMULATION, so the
# number does not depend on the runner's CPU, its load, or its neighbours --
# the entire class of variance the wall-clock series fights does not exist here.
# Measured spread over three back-to-back runs of one binary:
#
#   bench-hash          269,436,183 / 269,406,388 / 269,437,654   0.012%
#   bench-grammar-parse  50,299,105 /  50,328,170 /  50,282,570   0.09%
#   bench-fib (JIT on) 1,230,716,337 / 1,230,716,715              0.00003%
#
# So the detectable change is ~0.1% rather than 16-33%: about 200x the
# resolution, which is what makes a 2% alarm meaningful.
#
# TWO THINGS THIS NUMBER IS NOT:
#
# - It is not time. A change that removes 10% of the instructions but adds a
#   cache-missing indirection is slower, and this series will happily call it an
#   improvement. Instruction counts localize a change; the wall-clock series
#   confirms it mattered. Read them together, keep both.
# - It is not stable across toolchains. Ir is a property of the compiled
#   binary, so a rustc bump, a codegen change or a linker change steps the whole
#   series at once. That is a legible one-time step, unlike the random walk it
#   replaces -- but do not read such a step as a regression.
#
# THE ALLOCATION COLUMN COMES OUT OF THE SAME PASS, FOR FREE.
#
# Callgrind records a call count for every (caller, callee) edge, so the number
# of heap allocations is already in the profile it writes: it is the call count
# of the allocator entry points. Reading it costs one awk pass over the output
# file that used to be thrown away (`--callgrind-out-file=/dev/null`), not a
# second instrumented run -- which is why this column is on by default where the
# older `--tool=memcheck` pass (roughly tripling the script's wall time) was
# opt-in. The instruction counts are unaffected: nothing about the callgrind
# invocation changed except where its output goes, so the Ir series continues
# across this change.
#
# It is at least as reproducible as the instruction count. Measured over repeated
# runs of one binary:
#
#   bench-hash          237,793 / 237,793 / 237,793                 0%
#   bench-grammar-parse  38,862 /  38,858 /  38,861                 0.010%
#
# (Ir over the same three runs: 0.012% and 0.016%.) A wider two-run sample put
# eight of ten series within 0.01% and four of them at exactly zero. Where a
# count does move it is the same per-process `HashMap` seeding that moves Ir,
# reaching the allocator through a string or table whose growth depends on
# iteration order. It is also the more stable of the two across toolchains: a
# rustc bump re-codegens every instruction, but it does not change how many times
# the program asks for memory.
#
# THE ONE BIG EXCEPTION IS THE COLD-PRECOMPILATION RUN, and this column makes it
# unmissable: the tenth series in that sample was `bench-json-fast`, at 1,777,030
# allocations then 1,311,894 -- **-26%**, from nothing but the module
# precompilation cache, which the first run after a build has to populate. That
# is the same trap the perf-tuning skill's §0 documents as 650M Ir (34% of the
# run), measured on the same benchmark. A LOCAL A/B therefore has to compare warm
# against warm, or it will read a 26% allocation "win" that is only a populated
# cache.
#
# Every measurement explicitly warms its benchmark in both JIT modes before
# callgrind starts. This is independent of workflow event and step ordering, so
# push-triggered deterministic-only runs measure the same warm cache state as
# local runs and workflow_dispatch.
#
# WHY THE SYMBOL SET BELOW, and why counting two layers would be wrong: the libc
# entry points are counted, not Rust's `__rust_alloc*` shims. The shims are
# ordinary functions that LLVM may inline into their callers -- which would
# undercount silently, and differently per codegen unit -- while `malloc` and its
# siblings are dynamic symbols valgrind always resolves. Rust's allocator lowers
# onto them one-to-one, which the profile shows directly: on `bench-hash`,
# `__rustc::__rust_alloc` 236,405 -> `__rdl_alloc` 236,405 -> `malloc` 236,419
# (the extra 14 are libc's own), plus 1,321 through `__rust_realloc` and 11
# through `__rust_alloc_zeroed`.
#
# Entry points must not be mixed with ones they themselves call: glibc's
# `reallocarray` calls `realloc`, so counting both bills one allocation twice.
# `malloc`/`calloc`/`realloc` and the memalign family (Rust uses
# `posix_memalign` for an alignment above 16) all reach `_int_malloc` /
# `_mid_memalign` independently, so counting those is not double counting --
# and counting the internals instead would be, since they are also reached from
# each other.
#
# Since ADR-19198 the default build's Rust allocations go to a statically
# linked jemalloc whose entry points are `_rjem_`-prefixed (C libraries keep
# glibc's malloc), so those are counted as well: `_rjem_malloc`/`_rjem_calloc`/
# `_rjem_realloc` for the ordinary alignments and `_rjem_mallocx`/
# `_rjem_rallocx` for an alignment above 16 or a zeroed over-aligned block.
# None of the five calls another through its public symbol. On bench-class the
# two builds count 101,200 (glibc) and 100,899 (jemalloc): the same series.
#
# The count is therefore every allocation the process makes, mutsu's and its C
# dependencies' alike, which is what memcheck's "total heap usage: N allocs"
# reports as well. The two agree closely but not exactly -- 237,793 here against
# memcheck's 237,590 on `bench-hash`, 0.09% -- because they are different
# instrumented runs of the program, and memcheck's own malloc replacement sees a
# slightly different set (the dynamic loader's `__minimal_malloc`, for one, is
# its own bump allocator and is in neither number). Neither is "the true count"
# to be reconciled against the other; what matters is that each is stable enough
# to compare a commit against its predecessor, which the spread above shows.
#
# What this column is NOT is bytes: callgrind counts calls, not arguments, so
# a run that allocates the same number of larger blocks looks identical.
# BENCH_DET_BYTES=1 adds a `bytes` column from a `--tool=memcheck` pass for
# local investigation; it roughly triples the script's wall time, so CI does not
# set it, and the column is appended last so a reader of the default three can
# ignore it.
#
# THE `@net` ROWS: THE SAME COUNTS WITH THE INTERPRETER'S OWN STARTUP TAKEN OUT.
#
# Every raw row above includes mutsu's startup (loader, runtime and prelude
# initialisation, the precompilation-cache probe): a constant floor under every
# file, large next to a light benchmark, so a 10% change in the benchmark's own
# work moves the raw count by far less (an `int-arith` that is mostly floor
# barely reads a regression). For each benchmark and JIT mode the script also
# prints `<name>@net` / `<name>@net+jit`: the raw count minus the count of an
# EMPTY script measured in the same job, in the same JIT mode, by the same
# callgrind invocation. The raw rows stay, unchanged, so the older series
# continues; the net rows are an addition, not a replacement.
#
# Why subtract a measured baseline rather than toggle collection around the
# workload (`--toggle-collect`): the baseline needs no knowledge of the
# interpreter's function names, which are the first thing a refactor renames,
# and it cannot silently collect nothing (a mistyped toggle yields an empty
# profile that reads as "this benchmark became free"). What it costs is a small
# honesty limit, stated here rather than hidden: the net count still contains
# everything the benchmark does that an empty script does not -- parsing and
# compiling the file, loading the modules it `use`s, and the warm-up runs the
# section convention adds (none under BENCH_DET=1, where the workload runs once).
# It is "this file minus a bare interpreter", not "the timed section alone".
# Counts below the baseline clamp to 0 rather than going negative.
#
# Cost: about 4 minutes for the whole suite per configuration on a 4-core box
# (callgrind is ~90x slower than native, and the benchmarks are short). The
# JIT-on pass is cheaper than the JIT-off one, because there are fewer
# instructions to simulate.
set -euo pipefail

MUTSU=${MUTSU_BIN:-target/release/mutsu}
# Generous: callgrind is ~90x native, and the slowest benchmark (bench-threads,
# whose workers callgrind serializes onto one core) takes ~60s here.
TIMEOUT=${BENCH_DET_TIMEOUT:-600}
WANT_BYTES=${BENCH_DET_BYTES:-0}
CG_OUT=${BENCH_DET_CG_OUT:-tmp/bench-det-cg.out}

# Sum the call counts of the allocator entry points in a callgrind output file.
# A call is recorded as a `cfn=` (called function) line followed by
# `calls=<n> <target line>`, so the count wanted is the sum of `calls=` over the
# edges whose callee is an allocator.
#
# Two properties of the format have to be honoured, and getting either wrong
# undercounts silently rather than failing:
#
#   1. Name compression. A function name is spelled out once, as `<id> <name>`,
#      and referred to as `<id>` alone afterwards -- so the id->name map has to
#      be carried. `fn=` (the function being defined) and `cfn=` (a callee)
#      share ONE namespace, so an id introduced by `fn=` must be recorded too:
#      `malloc` is normally first seen as a callee but `calloc` and `realloc`
#      are first seen as `fn=`, and a map fed only from `cfn=` lines therefore
#      counts the first and misses the other two. (`fl=`/`ob=` and their `c`
#      forms are separate namespaces and must not be mixed in.)
#   2. Cycle/recursion suffixes: callgrind may name a second entry to the same
#      function `malloc'"'"'2`, which is the same allocator.
CG_ALLOC_AWK='
/^(fn|cfn)=/ {
    line = $0
    isc = (substr($0, 1, 1) == "c")
    sub(/^c?fn=/, "", line)
    name = line
    if (match(line, /^\([0-9]+\)/)) {
        id = substr(line, RSTART, RLENGTH)
        rest = substr(line, RSTART + RLENGTH)
        sub(/^ +/, "", rest)
        if (rest != "") { nm[id] = rest }
        name = nm[id]
    }
    sub(/'"'"'[0-9]+$/, "", name)
    cur = isc ? name : ""
    next
}
/^calls=/ {
    if (cur in want) {
        n = $0
        sub(/^calls=/, "", n)
        split(n, f, " ")
        total += f[1]
        if (substr(cur, 1, 6) == "_rjem_") { rj += f[1] }
    }
    cur = ""
    next
}
BEGIN {
    split("malloc calloc realloc aligned_alloc posix_memalign memalign _rjem_malloc _rjem_calloc _rjem_realloc _rjem_mallocx _rjem_rallocx", a, " ")
    for (i in a) want[a[i]] = 1
}
END { if (rjem) print total + 0, rj + 0; else print total + 0 }
'

# --self-test: run CG_ALLOC_AWK against a synthetic profile with a known answer.
# The extractor's failure mode is a silent undercount -- an allocator whose name
# it fails to resolve simply contributes nothing, and the total stays plausible
# (the `cfn=`-only version of this was 1,374 low on bench-hash and looked fine),
# so there is nothing for a human to notice. This fixture therefore includes
# every shape that has been got wrong or could be: an id introduced by `fn=` and
# used by `cfn=`, an id introduced by `cfn=`, a recursion-suffixed name, a
# same-numbered id in the FILE namespace (which must not be mistaken for a
# function), and a non-allocator callee.
self_test() {
    local fixture expected got
    fixture=$(printf '%s\n' \
        'events: Ir' \
        'fl=(1) /src/a.rs' \
        'fn=(2) calloc' \
        '1 10' \
        'fn=(3) realloc' \
        '2 10' \
        'fl=(2) /src/not-a-function.rs' \
        'fn=(4) work' \
        '3 10' \
        'cfn=(5) malloc' \
        'calls=7 0' \
        '3 100' \
        'cfn=(2)' \
        'calls=3 0' \
        '3 100' \
        'cfn=(3)' \
        'calls=2 0' \
        '3 100' \
        'cfn=(6) free' \
        'calls=9 0' \
        '3 100' \
        'fn=(7) malloc'\''2' \
        '4 10' \
        'fn=(8) other' \
        '5 10' \
        'cfn=(7)' \
        'calls=5 0' \
        '5 100' \
        'cfn=(9) posix_memalign' \
        'calls=1 0' \
        '5 100' \
        'cfn=(10) _rjem_malloc' \
        'calls=4 0' \
        '5 100' \
        'cfn=(11) _rjem_sdallocx' \
        'calls=4 0' \
        '5 100')
    expected=22   # malloc 7 + calloc 3 + realloc 2 + malloc'2 5 + posix_memalign 1 + _rjem_malloc 4
    got=$(printf '%s\n' "$fixture" | awk "$CG_ALLOC_AWK")
    if [ "$got" != "$expected" ]; then
        echo "bench-det --self-test: FAILED -- allocator edges summed to $got, expected $expected." >&2
        echo "  The callgrind name map is wrong; every allocation count this script" >&2
        echo "  prints is suspect. See the CG_ALLOC_AWK comment for the two traps." >&2
        return 1
    fi
    # `free` must not be counted, and neither must a file-namespace id collision.
    # With -v rjem=1 the second number is the jemalloc share, which measure()
    # needs to tell a real count from one whose `_rjem_*` names were lost.
    got=$(printf '%s\n' "$fixture" | awk -v rjem=1 "$CG_ALLOC_AWK")
    if [ "$got" != "22 4" ]; then
        echo "bench-det --self-test: FAILED -- -v rjem=1 printed '$got', expected '22 4'." >&2
        return 1
    fi
    # A profile with glibc edges only -- what a run that lost every jemalloc
    # name looks like (#22970) -- must report no jemalloc calls.
    got=$(printf '%s\n' "$fixture" | grep -v '_rjem_' | awk -v rjem=1 "$CG_ALLOC_AWK")
    if [ "${got#* }" != 0 ]; then
        echo "bench-det --self-test: FAILED -- a glibc-only profile reported '$got' (jemalloc share must be 0)." >&2
        return 1
    fi
    echo "bench-det --self-test: ok (22 allocator calls, 4 of them jemalloc; a glibc-only profile reports none)"
}

if [ "${1:-}" = --self-test ]; then
    self_test
    exit
fi

# --alloc-awk: print the allocator-edge extractor so scripts/call-path-ab.sh
# reads allocation counts with this one implementation instead of a copy.
if [ "${1:-}" = --alloc-awk ]; then
    printf '%s\n' "$CG_ALLOC_AWK"
    exit
fi

WARMUP_ONLY=0
if [ "${1:-}" = --warmup ]; then
    WARMUP_ONLY=1
    shift
fi

# No arguments: the whole suite. Named files select a subset for local work and
# for the warmup-only mode used by tests.
if [ "$#" -gt 0 ]; then
    benches=("$@")
else
    benches=(benchmarks/*.raku)
fi

# Tells benchmarks to use their callgrind-sized inputs and populates bytecode
# precompilation caches separately for both JIT settings.
export BENCH_DET=1
warm() { # $1=bench-file
    echo "bench-det: warming $1 (JIT off and on)" >&2
    MUTSU_JIT=off timeout "$TIMEOUT" "$MUTSU" "$1" >/dev/null
    MUTSU_JIT=on timeout "$TIMEOUT" "$MUTSU" "$1" >/dev/null
}

for bench in "${benches[@]}"; do
    warm "$bench"
done

if [ "$WARMUP_ONLY" = 1 ]; then
    exit
fi

# After --self-test, which is pure text processing and must work on a box with no
# valgrind (it runs in the CI checks job, which installs none).
if ! command -v valgrind >/dev/null 2>&1; then
    echo "bench-det: valgrind not found; install it (apt-get install -y valgrind)" >&2
    exit 1
fi

mkdir -p "$(dirname "$CG_OUT")"

# The startup baseline for the `@net` rows: an empty script (see above), next to
# the callgrind output (tmp/ by default), created exclusively by mktemp.
EMPTY=$(mktemp "$(dirname "$CG_OUT")/bench-det-empty.XXXXXX")
trap 'rm -f "$EMPTY"' EXIT
mv "$EMPTY" "$EMPTY.raku"
EMPTY="$EMPTY.raku"
warm "$EMPTY"

# Whether the binary links jemalloc (ADR-19198's default build). Its symbol
# table names `_rjem_malloc`; a build with the system allocator does not, and
# then a profile with no `_rjem_*` edge is the normal case.
if grep -aq '_rjem_malloc' "$MUTSU" 2>/dev/null; then
    LINKS_JEMALLOC=1
else
    LINKS_JEMALLOC=0
fi

measure() { # $1=bench-file; sets $ir and $allocs
    local raw counts rj err
    ir=NA
    allocs=NA
    err="$CG_OUT.stderr"
    rm -f "$CG_OUT" "$err"
    # callgrind prints "I   refs:      269,396,968" as its last summary line;
    # that is the whole instruction measurement, so no callgrind_annotate pass
    # is needed. The output file is kept only for the allocation counts, and
    # valgrind's stderr for the diagnostic below.
    timeout "$TIMEOUT" valgrind --tool=callgrind --callgrind-out-file="$CG_OUT" \
        "$MUTSU" "$1" 2>"$err" >/dev/null || true
    raw=$(sed -n 's/.*I  *refs: *//p' "$err" | tr -d ', ')
    if [ -n "${raw:-}" ]; then ir=$raw; fi
    # A timed-out or crashed run leaves no usable profile; NA rather than 0, so
    # a failed measurement cannot read as "this benchmark stopped allocating".
    if [ "$ir" != NA ] && [ -s "$CG_OUT" ]; then
        if counts=$(awk -v rjem=1 "$CG_ALLOC_AWK" "$CG_OUT"); then
            allocs=${counts% *}
            rj=${counts#* }
            # Every Rust allocation of a jemalloc build goes through `_rjem_*`,
            # so a profile with none of them lost those names (#22970: about
            # one CI run in 170 recorded ~100 allocations, glibc's alone, for
            # every benchmark). Record NA rather than that count, and say why.
            if [ "$LINKS_JEMALLOC" = 1 ] && [ "$rj" = 0 ]; then
                allocs=NA
                {
                    echo "bench-det: $1: no _rjem_* allocator edge in a jemalloc build; allocations recorded as NA (#22970)"
                    echo "bench-det:   unresolved function names in the profile: $(grep -cE '^c?fn=\([0-9]+\) 0x' "$CG_OUT")"
                    echo "bench-det:   named functions in the profile: $(grep -cE '^c?fn=\([0-9]+\) [^0]' "$CG_OUT")"
                    echo "bench-det:   valgrind stderr:"
                    sed 's/^/bench-det:     /' "$err"
                } >&2
            fi
        fi
    fi
    rm -f "$CG_OUT" "$err"
}

bytes() { # $1=bench-file -> bytes allocated, or NA
    local n
    n=$(timeout "$TIMEOUT" valgrind --tool=memcheck --error-exitcode=0 \
            "$MUTSU" "$1" 2>&1 >/dev/null |
        sed -n 's/.*total heap usage:.* \([0-9,]*\) bytes allocated.*/\1/p' | tr -d ',') || true
    if [ -n "${n:-}" ]; then printf '%s' "$n"; else printf 'NA'; fi
}

# $1=value $2=baseline -> value-baseline clamped at 0, or NA if either is NA
net() {
    if [ "$1" = NA ] || [ "$2" = NA ]; then
        echo NA
    else
        awk -v v="$1" -v b="$2" 'BEGIN{ d = v - b; printf "%d\n", (d < 0 ? 0 : d) }'
    fi
}

emit() { # $1=row-name $2=bench-file; leaves the counts in LAST_IR / LAST_ALLOCS
    local ir allocs
    measure "$2"
    LAST_IR=$ir
    LAST_ALLOCS=$allocs
    if [ "$WANT_BYTES" = 1 ]; then
        printf '%s\t%s\t%s\t%s\n' "$1" "$ir" "$allocs" "$(bytes "$2")"
    else
        printf '%s\t%s\t%s\n' "$1" "$ir" "$allocs"
    fi
}

# The empty script's own counts, per JIT mode: the floor the `@net` rows subtract.
measure_baseline() { # $1=off|on -> sets BASE_IR / BASE_ALLOCS
    MUTSU_JIT=$1 measure "$EMPTY"
    BASE_IR=$ir
    BASE_ALLOCS=$allocs
}
measure_baseline off
OFF_IR=$BASE_IR OFF_ALLOCS=$BASE_ALLOCS
measure_baseline on
ON_IR=$BASE_IR ON_ALLOCS=$BASE_ALLOCS

emit_net() { # $1=row-name $2=baseline ir $3=baseline allocs (after an emit)
    local t=$'\t' row
    row="$1${t}$(net "$LAST_IR" "$2")${t}$(net "$LAST_ALLOCS" "$3")"
    if [ "$WANT_BYTES" = 1 ]; then row="$row${t}NA"; fi
    printf '%s\n' "$row"
}

for bench in "${benches[@]}"; do
    name=$(basename "$bench" .raku)
    # Same two series as scripts/bench-ci.sh, under the same names, so a row
    # can be read across both histories: the plain one pins MUTSU_JIT=off as
    # the interpreter baseline, `+jit` is the default configuration.
    MUTSU_JIT=off emit "$name" "$bench"
    emit_net "$name@net" "$OFF_IR" "$OFF_ALLOCS"
    MUTSU_JIT=on emit "$name+jit" "$bench"
    emit_net "$name@net+jit" "$ON_IR" "$ON_ALLOCS"
done
