#!/usr/bin/env bash
# Print one TSV row describing the CPU this job runs on, for the bench CI's
# `bench-runners.tsv` on the bench-data branch (.github/workflows/bench.yml).
#
# Why: the `runner` column of bench-history.tsv (`4c-x86_64-ubuntu24`) names
# the runner *class*, but the hosted pool behind one class mixes CPU
# generations, and some benchmarks move by ~50% between them while rakudo
# barely moves (the bimodal clusters in docs/benchmarks.md, "Reading the
# numbers"). Without the CPU model in the history that split can only be
# inferred from the timings themselves. This row records it, so a series can
# be split by host CPU instead of guessed at.
#
# Columns (also printed as a header with --header):
#   cpu_model  family_model_stepping  mhz  l1d  l1i  l2  l3  isa  microcode  kernel
#
# - `isa` is the highest of a short ladder of feature levels the CPU reports
#   (avx512f > avx2 > sse4_2 > base), not the full flag list: the flag list is
#   ~1 KB per row and the ladder is what separates the host generations.
# - Every field is NA when it cannot be read; the script never fails, because
#   bench history must not gate main.
# - Tabs and CRs inside a value are flattened so the TSV keeps its shape.
set -uo pipefail

if [ "${1:-}" = "--header" ]; then
    printf 'cpu_model\tfamily_model_stepping\tmhz\tl1d\tl1i\tl2\tl3\tisa\tmicrocode\tkernel\n'
    exit 0
fi

clean() { # value -> value with tabs/CRs/newlines flattened, NA when empty
    local v
    v=$(printf '%s' "$1" | tr '\t\r\n' '   ' | sed 's/^ *//; s/ *$//; s/  */ /g')
    printf '%s' "${v:-NA}"
}

# The first /proc/cpuinfo processor block's value for a key.
cpuinfo() {
    awk -F': *' -v k="$1" '$1 ~ "^"k"[ \t]*$" {print $2; exit}' /proc/cpuinfo 2>/dev/null
}

# lscpu's value for a key (cache sizes are summed over instances there, e.g.
# "192 KiB (4 instances)", which is what we want: it is what lscpu prints).
lscpu_field() {
    LC_ALL=C lscpu 2>/dev/null | awk -F': *' -v k="$1" '$1 == k {print $2; exit}'
}

model=$(cpuinfo 'model name')
fms="$(cpuinfo 'cpu family')/$(cpuinfo 'model')/$(cpuinfo 'stepping')"
[ "$fms" = "//" ] && fms=""
mhz=$(cpuinfo 'cpu MHz')
microcode=$(cpuinfo 'microcode')
flags=" $(cpuinfo 'flags') "
case "$flags" in
    *" avx512f "*) isa=avx512f ;;
    *" avx2 "*) isa=avx2 ;;
    *" sse4_2 "*) isa=sse4_2 ;;
    "  ") isa="" ;;
    *) isa=base ;;
esac

printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
    "$(clean "$model")" "$(clean "$fms")" "$(clean "$mhz")" \
    "$(clean "$(lscpu_field 'L1d cache')")" "$(clean "$(lscpu_field 'L1i cache')")" \
    "$(clean "$(lscpu_field 'L2 cache')")" "$(clean "$(lscpu_field 'L3 cache')")" \
    "$(clean "$isa")" "$(clean "$microcode")" "$(clean "$(uname -r 2>/dev/null)")"
