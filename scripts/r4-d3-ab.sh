#!/bin/bash
# D3 ceiling probe A/B (measurement-only branch, never merged): run the base
# binary ($1) and the probe binary ($2) interleaved on the same VM, JIT on, and
# print per-benchmark medians of whole-script wall time and the in-process
# bench-section-seconds.
set -uo pipefail
A=$1
B=$2
N=${AB_RUNS:-61}
BENCHES="bench-class bench-json-fast-encode bench-json-fast"
export MUTSU_JIT=on
med() { sort -g "$1" | awk '{v[NR]=$1} END{print v[int((NR+1)/2)]}'; }
one() { # bin bench -> "wall section"
    local s e sec cache
    # One module cache per binary: the cache is keyed by the executable, so
    # alternating two binaries over one cache recompiles on every run.
    cache=$PWD/tmp/ab/cache-$(echo "$1" | md5sum | cut -c1-12)
    s=$(date +%s.%N)
    sec=$(XDG_CACHE_HOME=$cache timeout 120 "$1" "benchmarks/$2.raku" 2>/dev/null | sed -n 's/^bench-section-seconds: //p' | tail -1)
    e=$(date +%s.%N)
    echo "$(echo "$e - $s" | bc) ${sec:-NA}"
}
mkdir -p tmp/ab
for b in $BENCHES; do
    one "$A" "$b" >/dev/null; one "$B" "$b" >/dev/null # warm the module cache
    : > "tmp/ab/$b.a.w"; : > "tmp/ab/$b.a.s"; : > "tmp/ab/$b.b.w"; : > "tmp/ab/$b.b.s"
    for i in $(seq "$N"); do
        if [ $((i % 2)) = 0 ]; then order="a b"; else order="b a"; fi
        for side in $order; do
            bin=$A; [ "$side" = b ] && bin=$B
            read -r w s <<<"$(one "$bin" "$b")"
            echo "$w" >> "tmp/ab/$b.$side.w"; echo "$s" >> "tmp/ab/$b.$side.s"
        done
    done
done
printf '| benchmark | base wall | probe wall | wall change | base section | probe section | section change |\n'
printf '|---|---:|---:|---:|---:|---:|---:|\n'
for b in $BENCHES; do
    aw=$(med "tmp/ab/$b.a.w"); bw=$(med "tmp/ab/$b.b.w")
    as=$(med "tmp/ab/$b.a.s"); bs=$(med "tmp/ab/$b.b.s")
    printf '| %s | %s | %s | %+.2f%% | %s | %s | %+.2f%% |\n' "$b" "$aw" "$bw" \
        "$(echo "($bw / $aw - 1) * 100" | bc -l)" "$as" "$bs" "$(echo "($bs / $as - 1) * 100" | bc -l)"
done
