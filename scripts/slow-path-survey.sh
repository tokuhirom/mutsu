#!/usr/bin/env bash
# Count the distinct `Class.method` shapes that reach the slow-path resolver
# dispatch (`run_instance_method_celled`) over many scripts (#11510).
#
# The static ratchet (scripts/check-slow-path.py) bounds how much slow-path
# code can be written; this is the dynamic measure of how much of it still
# runs. Counting distinct shapes, not calls, keeps the number stable against
# test churn: it moves only when a mechanism is retired.
#
# Each script reports one line at exit under MUTSU_VM_STATS=1:
#   [mutsu vm-stats] slow-path-shapes: N Class.method=count Class.method=count ...
# A file that spawns mutsu children (`is_run`, `run $*EXECUTABLE`) reports
# their lines too. The union over all files is printed.
#
# `--sites` ranks the call sites that entered the by-name method dispatcher
# (`call_method_with_values`) instead, from the `slow-path-sites` line, so the
# ratchet's sites that real workloads reach are retired first (#20195). One
# row per site: calls, files that reached it, `file:line`, then its methods
# with their calls, busiest first.
#
# Usage:
#   scripts/slow-path-survey.sh                  # all of t/ plus the roast whitelist
#   scripts/slow-path-survey.sh <file.t> ...     # just these files
#   scripts/slow-path-survey.sh --list           # also print every shape, with its calls
#   scripts/slow-path-survey.sh --sites [file...]  # rank the dispatcher's call sites
#
# Honours MUTSU_BIN (default target/release/mutsu), MUTSU_JOBS (default: the
# number of cores) and MUTSU_SURVEY_TIMEOUT (seconds per file, default 60).
# Roast files run with MUTSU_FUDGE=1, as `make roast` does.
set -u

BIN="${MUTSU_BIN:-target/release/mutsu}"
JOBS="${MUTSU_JOBS:-$(nproc 2>/dev/null || echo 4)}"
TIMEOUT="${MUTSU_SURVEY_TIMEOUT:-60}"
LIST=0
SITES=0
case "${1:-}" in
    --list)
        LIST=1
        shift
        ;;
    --sites)
        SITES=1
        shift
        ;;
esac

if [ ! -x "$BIN" ]; then
    echo "no such binary: $BIN (set MUTSU_BIN, or cargo build --release)" >&2
    exit 2
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

if [ "$#" -eq 0 ]; then
    find t -name '*.t' | LC_ALL=C sort > "$work/files"
    grep -v '^[[:space:]]*\(#\|$\)' roast-whitelist.txt >> "$work/files"
else
    printf '%s\n' "$@" > "$work/files"
fi

# The report line this run reads.
if [ "$SITES" -eq 1 ]; then
    REPORT=slow-path-sites
else
    REPORT=slow-path-shapes
fi

# One `key=count` token per line, each prefixed with the file it came from.
run_one() {
    local file="$1" fudge=""
    case "$file" in
        roast/*) fudge=1 ;;
    esac
    MUTSU_VM_STATS=1 MUTSU_FUDGE="$fudge" timeout "$TIMEOUT" "$BIN" "$file" \
        2>&1 >/dev/null </dev/null |
        grep -aoE "$REPORT: [0-9]+ .*" |
        sed -E "s/^$REPORT: [0-9]+ //" |
        tr ' ' '\n' |
        grep -E '^.+=[0-9]+$' |
        sed "s|^|$file |"
}
export -f run_one
export BIN TIMEOUT REPORT

xargs -P "$JOBS" -I{} bash -c 'run_one "$@"' _ {} < "$work/files" > "$work/lines" 2>/dev/null

if [ "$SITES" -eq 1 ]; then
    # `<file> <path>:<line>/<method>=<count>`; the path holds `/` and a method
    # name may hold `=` or `/`, so split after `:<line>/` and on the last `=`.
    awk '
        {
            token = $2
            eq = 0
            for (i = length(token); i > 0; i--) if (substr(token, i, 1) == "=") { eq = i; break }
            match(token, /:[0-9]+\//)
            slash = RSTART + RLENGTH - 1
            site = substr(token, 1, slash - 1)
            method = substr(token, slash + 1, eq - slash - 1)
            count = substr(token, eq + 1) + 0
            calls[site] += count
            mcalls[site SUBSEP method] += count
            if (!((site SUBSEP $1) in seen)) { seen[site SUBSEP $1] = 1; files[site]++ }
        }
        END {
            for (key in mcalls) {
                split(key, parts, SUBSEP)
                methods[parts[1]] = methods[parts[1]] " " parts[2] "=" mcalls[key]
            }
            for (site in calls) print calls[site], files[site], site methods[site]
        }
    ' "$work/lines" > "$work/sites"
    echo "files: $(wc -l < "$work/files"), dispatcher call sites reached: $(wc -l < "$work/sites"), calls: $(awk '{ n += $1 } END { print n + 0 }' "$work/sites")"
    # Busiest site first; each site's methods busiest first.
    sort -k1,1nr -k3,3 "$work/sites" | awk '
        {
            n = 0
            for (i = 4; i <= NF; i++) {
                eq = 0
                for (j = length($i); j > 0; j--) if (substr($i, j, 1) == "=") { eq = j; break }
                n++; name[n] = substr($i, 1, eq - 1); cnt[n] = substr($i, eq + 1) + 0
            }
            for (a = 2; a <= n; a++) for (b = a; b > 1 && cnt[b] > cnt[b - 1]; b--) {
                t = cnt[b]; cnt[b] = cnt[b - 1]; cnt[b - 1] = t
                t = name[b]; name[b] = name[b - 1]; name[b - 1] = t
            }
            line = $1 " " $2 " " $3
            for (a = 1; a <= n; a++) line = line " " name[a] "=" cnt[a]
            print line
        }
    '
    exit 0
fi

# One `Class.method=count` token per line, summed per shape.
awk '{ token = $2; eq = 0
       for (i = length(token); i > 0; i--) if (substr(token, i, 1) == "=") { eq = i; break }
       calls[substr(token, 1, eq - 1)] += substr(token, eq + 1) }
     END { for (k in calls) print k, calls[k] }' "$work/lines" |
    LC_ALL=C sort > "$work/shapes"

echo "files: $(wc -l < "$work/files"), distinct slow-path shapes: $(wc -l < "$work/shapes"), calls: $(awk '{ n += $2 } END { print n + 0 }' "$work/shapes")"
if [ "$LIST" -eq 1 ]; then
    sort -k2,2nr -k1,1 "$work/shapes"
fi
