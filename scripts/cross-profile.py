#!/usr/bin/env python3
"""cross-profile.py -- profile a fixed set of ecosystem test files under
callgrind and rank the functions that are hot across MANY distributions.

Fixing one slow distribution at a time finds levers that help that one
distribution. This measures a fixed, varied set of real test files instead and
ranks each function by how much of each file's instructions it costs, averaged
over the set, so the levers that help many modules rise to the top. The same set
measured with two binaries is an A/B of a change across the whole set.

    scripts/cross-profile.py select > tmp/cross-profile/set.tsv   # candidates
    scripts/cross-profile.py run --bin target/release/mutsu --out tmp/cross-profile/base
    scripts/cross-profile.py report tmp/cross-profile/base
    scripts/cross-profile.py report tmp/cross-profile/base --callers exec_call_func_op_general
    scripts/cross-profile.py compare tmp/cross-profile/base tmp/cross-profile/change

The set is `scripts/cross-profile-set.tsv` (`Dist<TAB>test file` per line,
`#` comments). `select` proposes candidates from the ecosystem ledger
(`scripts/ecosystem-ledger.sh pull` first): green, pure-Raku distributions with
a file that passes on mutsu in a few seconds. Curate its output by hand: drop
files that spawn processes, use threads or the network, or depend on the clock,
since those do not repeat under callgrind.

Each file runs inside the ecosystem sweep's bwrap sandbox (no network, read-only
root, throwaway HOME) on a scratch copy of its distribution: once to warm the
precompilation cache (repeated until a run compiles nothing), then once under
callgrind. Instruction counts are
deterministic for a deterministic program, so one measured run per file is
enough; `compare` shows each file's own delta, which exposes a file that is not.
"""

import argparse
import concurrent.futures
import glob
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "scripts"))

import ecosystem_common as eco  # noqa: E402

DEFAULT_SET = os.path.join(REPO, "scripts", "cross-profile-set.tsv")
WORK_ROOT = os.path.join(REPO, "tmp", "cross-profile", "work")
CALLGRIND = ["valgrind", "--tool=callgrind", "--dump-instr=no", "--collect-jumps=no"]


def slug(dist: str, path: str) -> str:
    return (dist.replace("::", "--") + "__" + path.replace("/", "_")).replace(" ", "_")


def read_set(path: str) -> list[tuple[str, str]]:
    entries = []
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.split("#", 1)[0].strip()
            if not line:
                continue
            dist, test = line.split("\t")[:2]
            entries.append((dist.strip(), test.strip()))
    return entries


# --- select ------------------------------------------------------------------

def cmd_select(args) -> int:
    records = glob.glob(os.path.join(REPO, "ecosystem", "dists", "*", "*.json"))
    if not records:
        sys.exit("no ledger here: run scripts/ecosystem-ledger.sh pull first")
    rows = []
    for rec in records:
        with open(rec, encoding="utf-8") as fh:
            d = json.load(fh)
        if d.get("status") != "green" or d.get("axis") != "pure":
            continue
        best = None
        for f in d.get("files", []):
            m = f.get("mutsu") or {}
            secs = m.get("secs") or 0
            if (f.get("cmp") == "parity" and m.get("verdict") == "pass"
                    and args.min_secs <= secs <= args.max_secs
                    and not re.search(args.exclude, f["path"], re.I)
                    and (best is None or secs > best[0])):
                best = (secs, f["path"], (f.get("raku") or {}).get("secs"))
        if best and not re.search(args.exclude, d["dist"], re.I):
            rows.append((d["dist"], best[1], best[0], best[2]))
    rows.sort(key=lambda r: -r[2])
    print("# dist\ttest file\t(mutsu s / raku s in the ledger)")
    for dist, path, ms, rs in rows:
        print(f"{dist}\t{path}\t# {ms} / {rs}")
    return 0


# --- run ---------------------------------------------------------------------

def checkout(dist: str) -> dict:
    out = subprocess.run([sys.executable, os.path.join(REPO, "scripts", "checkout-dist.py"),
                          dist, "--json"], capture_output=True, text=True, check=True)
    return json.loads(out.stdout)


def run_one(binary: str, dist: str, test: str, outdir: str, timeout: int) -> dict:
    key = slug(dist, test)
    result = {"dist": dist, "test": test, "key": key}
    try:
        plan = checkout(dist)
    except subprocess.CalledProcessError as e:
        result["error"] = f"checkout failed: {e.stderr.strip()[-300:]}"
        return result
    root = plan["root"]
    os.makedirs(WORK_ROOT, exist_ok=True)
    work = tempfile.mkdtemp(prefix=key[:40] + "-", dir=WORK_ROOT)
    try:
        copy = os.path.join(work, "dist")
        shutil.copytree(root, copy, symlinks=True)
        home = os.path.join(work, "home")
        cache = os.path.join(work, "cache")
        os.makedirs(home)
        os.makedirs(cache, mode=0o700)
        libs = [copy + lib[len(root):] if lib.startswith(root) else lib for lib in plan["libs"]]
        cmd = [binary] + [a for lib in libs for a in ("-I", lib)] + [test]
        env = {k: v for k, v in os.environ.items() if k != "MUTSU_FUDGE"}
        env["PATH"] = os.path.dirname(binary) + os.pathsep + env.get("PATH", "")
        # valgrind writes its own scratch files under TMPDIR; /tmp is read-only
        # in the sandbox, the distribution copy is not.
        scratch = os.path.join(copy, ".cross-profile-tmp")
        os.makedirs(scratch)
        env["TMPDIR"] = scratch

        def sandboxed(c):
            return eco.sandbox_wrap(c, copy, home, mem_kb=14_000_000,
                                    writable=[copy], cache_dir=cache)

        # Warm the precompilation cache until a run compiles nothing: a
        # module compiled cold can record inputs that differ from a warm load
        # (a type its dependency declares, seen only once that dependency is
        # loaded from the cache), so the second run may recompile it once more.
        env["MUTSU_PRECOMP_TRACE"] = "1"
        t0 = time.time()
        for attempt in range(1, 5):
            warm = subprocess.run(sandboxed(cmd), capture_output=True, text=True,
                                  errors="replace", timeout=timeout, cwd=copy, env=env)
            if "compiled and cached" not in warm.stderr:
                break
        result["warm_runs"] = attempt
        result["warm_secs"] = round(time.time() - t0, 2)
        result["warm_verdict"] = eco.tap_verdict(warm.stdout + warm.stderr, warm.returncode)
        del env["MUTSU_PRECOMP_TRACE"]
        cg_in = os.path.join(copy, ".cross-profile.cg")
        t0 = time.time()
        prof = subprocess.run(sandboxed(CALLGRIND + [f"--callgrind-out-file={cg_in}"] + cmd),
                              capture_output=True, text=True, errors="replace",
                              timeout=timeout * 40, cwd=copy, env=env)
        result["cg_secs"] = round(time.time() - t0, 2)
        result["verdict"] = eco.tap_verdict(prof.stdout + prof.stderr, prof.returncode)
        if result["verdict"] != "pass":
            result["stderr_tail"] = prof.stderr[-600:]
        m = re.search(r"Collected : (\d+)", prof.stderr)
        result["ir"] = int(m.group(1)) if m else None
        if os.path.exists(cg_in):
            shutil.move(cg_in, os.path.join(outdir, key + ".cg"))
    except subprocess.TimeoutExpired:
        result["error"] = "timeout"
    finally:
        shutil.rmtree(work, ignore_errors=True)
    return result


def cmd_run(args) -> int:
    if not eco.have_bwrap():
        sys.exit("bwrap not found: these are unaudited test suites, run them sandboxed")
    binary = os.path.abspath(args.bin)
    os.makedirs(args.out, exist_ok=True)
    entries = read_set(args.set)
    if args.only:
        entries = [e for e in entries if re.search(args.only, e[0])]
    results = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
        futs = {pool.submit(run_one, binary, d, t, args.out, args.timeout): (d, t)
                for d, t in entries}
        for fut in concurrent.futures.as_completed(futs):
            r = fut.result()
            results.append(r)
            print(f"{r['dist']:40} {r.get('verdict', r.get('error', '?')):8} "
                  f"Ir={r.get('ir')}", flush=True)
    results.sort(key=lambda r: r["key"])
    meta_path = os.path.join(args.out, "results.json")
    old = {}
    if os.path.exists(meta_path):
        with open(meta_path, encoding="utf-8") as fh:
            old = {r["key"]: r for r in json.load(fh)["results"]}
    old.update({r["key"]: r for r in results})
    with open(meta_path, "w", encoding="utf-8") as fh:
        json.dump({"bin": binary, "results": sorted(old.values(), key=lambda r: r["key"])},
                  fh, indent=1)
    return 0


# --- report ------------------------------------------------------------------

FN_LINE = re.compile(r"^\s*([\d,]+)\s+(?:\([^)]*\)\s+)?(.*)$")
# `--tree=caller` blocks: callers marked `<`, the function itself `*`.
CALLER = re.compile(r"^\s*([\d,]+)\s+\([^)]*\)\s+<\s+(.*)$")
STAR = re.compile(r"^\s*([\d,]+)\s+\([^)]*\)\s+\*\s+(.*)$")


def clean_name(raw: str) -> str:
    name = raw.strip()
    name = re.sub(r"\s*\[[^\]]*\]$", "", name)       # [object]
    name = re.sub(r"^\S*?:(?=<|[A-Za-z_])", "", name, count=1)  # file:
    return name


def annotate(cg: str, inclusive: bool) -> tuple[int, dict]:
    out = subprocess.run(["callgrind_annotate", f"--inclusive={'yes' if inclusive else 'no'}",
                          "--threshold=100", cg], capture_output=True, text=True).stdout
    total, fns = 0, {}
    for line in out.splitlines():
        m = FN_LINE.match(line)
        if not m:
            continue
        ir = int(m.group(1).replace(",", ""))
        rest = m.group(2)
        if "PROGRAM TOTALS" in rest:
            total = ir
            continue
        name = clean_name(rest)
        # A recursive function's nested entries are reported as `f'2`, `f'3`:
        # their self cost is the function's, their inclusive cost is already
        # inside the outermost entry's.
        base = re.sub(r"'\d+$", "", name)
        if base != name:
            if inclusive:
                continue
            name = base
        fns[name] = fns.get(name, 0) + ir
    return total, fns


def load_results(outdir: str) -> list[dict]:
    with open(os.path.join(outdir, "results.json"), encoding="utf-8") as fh:
        return [r for r in json.load(fh)["results"]
                if r.get("ir") and os.path.exists(os.path.join(outdir, r["key"] + ".cg"))]


def cmd_report(args) -> int:
    results = load_results(args.outdir)
    n = len(results)
    if args.callers:
        return report_callers(args, results)
    for inclusive in (False, True):
        share_sum, hits = {}, {}
        for r in results:
            total, fns = annotate(os.path.join(args.outdir, r["key"] + ".cg"), inclusive)
            if not total:
                continue
            for name, ir in fns.items():
                s = ir / total
                share_sum[name] = share_sum.get(name, 0.0) + s
                if s >= args.hit:
                    hits[name] = hits.get(name, 0) + 1
        kind = "inclusive" if inclusive else "self"
        rows = sorted(share_sum.items(), key=lambda kv: -kv[1])
        if inclusive:
            rows = [kv for kv in rows if kv[1] / n < args.max_inclusive]
        print(f"\n## {kind} cost, mean share of each file's Ir over {n} files\n")
        print(f"| mean % | files >= {args.hit:.0%} | function |")
        print("|---:|---:|---|")
        for name, s in rows[:args.top]:
            print(f"| {100 * s / n:.2f} | {hits.get(name, 0)} | `{name[:140]}` |")
    return 0


def report_callers(args, results) -> int:
    """Aggregate the immediate callers of functions matching --callers."""
    pat = re.compile(args.callers)
    agg = {}
    for r in results:
        cg = os.path.join(args.outdir, r["key"] + ".cg")
        out = subprocess.run(["callgrind_annotate", "--tree=caller", "--inclusive=yes",
                              "--threshold=100", cg], capture_output=True, text=True).stdout
        total = r["ir"]
        for block in out.split("\n\n"):
            lines = block.splitlines()
            star = [STAR.match(l) for l in lines]
            star = [m for m in star if m]
            if not star or not pat.search(clean_name(star[0].group(2))):
                continue
            for line in lines:
                m = CALLER.match(line)
                if not m:
                    continue
                ir = int(m.group(1).replace(",", ""))
                name = re.sub(r"\s*\(\d[\d,]*x\)", "", clean_name(m.group(2)))
                agg[name] = agg.get(name, 0.0) + ir / total
    n = len(results)
    print(f"\n## callers of /{args.callers}/, mean share of each file's Ir over {n} files\n")
    print("| mean % | caller |")
    print("|---:|---|")
    for name, s in sorted(agg.items(), key=lambda kv: -kv[1])[:args.top]:
        print(f"| {100 * s / n:.2f} | `{name[:140]}` |")
    return 0


def cmd_compare(args) -> int:
    a = {r["key"]: r for r in load_results(args.a)}
    b = {r["key"]: r for r in load_results(args.b)}
    keys = sorted(set(a) & set(b))
    print("| file | A Ir | B Ir | delta |")
    print("|---|---:|---:|---:|")
    ratios = []
    for k in keys:
        ra, rb = a[k]["ir"], b[k]["ir"]
        ratios.append(rb / ra)
        print(f"| {a[k]['dist']} {a[k]['test']} | {ra:,} | {rb:,} | {100 * (rb / ra - 1):+.2f}% |")
    if ratios:
        geo = 1.0
        for x in ratios:
            geo *= x
        geo **= 1 / len(ratios)
        print(f"\n{len(ratios)} files, geometric mean delta {100 * (geo - 1):+.2f}%")
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd", required=True)
    s = sub.add_parser("select", help="propose candidate files from the ledger")
    s.add_argument("--min-secs", type=float, default=1.0)
    s.add_argument("--max-secs", type=float, default=12.0)
    s.add_argument("--exclude", default=r"meta|stress|concurren|async|server|client|socket"
                                          r"|connect|proc|thread|supply|pg\b|mysql|http|perf")
    s.set_defaults(fn=cmd_select)
    r = sub.add_parser("run", help="measure the set with one binary")
    r.add_argument("--bin", required=True)
    r.add_argument("--set", default=DEFAULT_SET)
    r.add_argument("--out", required=True)
    r.add_argument("--jobs", type=int, default=3)
    r.add_argument("--timeout", type=int, default=120, help="seconds for the warm run")
    r.add_argument("--only", help="regex on the distribution name")
    r.set_defaults(fn=cmd_run)
    p = sub.add_parser("report", help="rank functions across the measured set")
    p.add_argument("outdir")
    p.add_argument("--top", type=int, default=40)
    p.add_argument("--hit", type=float, default=0.01, help="share that counts a file as hit")
    p.add_argument("--max-inclusive", type=float, default=0.25,
                   help="hide inclusive rows above this mean share (main loop frames)")
    p.add_argument("--callers", help="regex: show the callers of matching functions instead")
    p.set_defaults(fn=cmd_report)
    c = sub.add_parser("compare", help="per-file Ir of two measured runs")
    c.add_argument("a")
    c.add_argument("b")
    c.set_defaults(fn=cmd_compare)
    args = ap.parse_args()
    return args.fn(args)


if __name__ == "__main__":
    sys.exit(main())
