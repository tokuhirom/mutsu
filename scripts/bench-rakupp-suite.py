#!/usr/bin/env python3
"""Time Raku++'s own benchmark suite on mutsu, Rakudo and Raku++.

Raku++ (https://github.com/ash/rakupp) publishes how it compares with Rakudo
and mutsu on its own kernels (its tools/bench/, timed by its
tools/run-bench.raku, written up in its docs/status/BENCHMARKS.md). Those
figures are taken on Raku++'s machine at its release cadence, against whatever
mutsu was installed there. This script takes the same kernels to our bench
CI, so the comparison is a series on `bench-data` (`rakupp-suite`) measured
on every engine in the same job, like the `wall` series for benchmarks/.

The kernel list is Raku++'s own: the `%( :name<..>, :file(..) )` entries of
tools/run-bench.raku in the checkout given with --rakupp-src, which the
workflow checks out at the same release tag as the rakupp binary it times
(bench.yml's RAKUPP_VERSION). A kernel the list marks
  * `:rat<fat>` is run the way run-bench runs it: rakupp gets `--rat=fat`,
    Rakudo and mutsu `-I tools/bench/lib -MRatFat` (one line that sets
    $*RAT-OVERFLOW to FatRat);
  * `:needs<Module>` is skipped (it needs a distribution installed in every
    engine) and reported as `skipped`.

Each kernel is first run once on every engine (the correctness run, also the
warm-up whose time is discarded). Rakudo is the oracle: a mutsu run that
fails, times out or prints something else than Rakudo is not timed, its
median is NA, and the kernel is listed in --status with the reason. Every
engine that passed is then timed --runs times, interleaved (each round runs
every engine once, back to back), so a load spike hits all lanes.

stdout: one row per kernel in bench-ci.sh's column layout (the `wall`
series' measured columns), named `<kernel>+jit` because mutsu runs in its
default configuration (JIT on), which is the series bench-visualize.py reads
ratios from:

    benchmark mutsu_median_s mutsu_min_s raku_median_s ratio runs
    rakupp_median_s ratio_rakupp raku_version rakupp_version

--status writes `kernel<TAB>status<TAB>detail` for every kernel: `ok`,
`mismatch` (output differs from Rakudo), `fail` (non-zero exit), `timeout`,
`slow` (correctness run longer than --slow seconds: its single run is the
figure, as run-bench does), `skipped`, or `no-oracle` (Rakudo itself failed).
"""

import argparse
import os
import re
import statistics
import subprocess
import sys
import time



def kernels(src):
    """[(name, file, rat, needs)] in run-bench.raku's order."""
    text = open(os.path.join(src, "tools", "run-bench.raku"), encoding="utf-8").read()
    out = []
    # The list is `my @benches = %( ... ), %( ... );`; each entry runs up to
    # the next `%(`, and the list ends at the first `;` outside a quote.
    start = text.find("my @benches")
    if start < 0:
        sys.exit("bench-rakupp-suite: no `my @benches` in tools/run-bench.raku")
    end = text.find(");\n", start)
    # Comment lines name keys of the entry they precede (`:rat<fat>` in pi's).
    code = "\n".join(l for l in text[start:end].splitlines()
                     if not l.lstrip().startswith("#"))
    for body in code.split("%(")[1:]:
        name = re.search(r":name<([^>]+)>", body)
        file = re.search(r':file\("([^"]+)"\)', body)
        if not (name and file):
            continue
        rat = re.search(r":rat<([^>]+)>", body)
        needs = re.search(r":needs<([^>]+)>", body)
        out.append((name.group(1), file.group(1),
                    rat.group(1) if rat else None,
                    needs.group(1) if needs else None))
    if not out:
        sys.exit("bench-rakupp-suite: no kernels found in tools/run-bench.raku "
                 "(did its list format change?)")
    return out


def version_of(binary):
    try:
        p = subprocess.run([binary, "--version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return "NA"
    line = (p.stdout or p.stderr).splitlines()[:1]
    return line[0].replace("\t", " ").replace("\r", " ") if line else "NA"


def run_once(cmd, timeout, cwd):
    """-> (status, stdout, seconds); status is ok / fail / timeout."""
    t0 = time.perf_counter()
    try:
        p = subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=cwd)
    except subprocess.TimeoutExpired:
        return "timeout", None, time.perf_counter() - t0
    dt = time.perf_counter() - t0
    if p.returncode != 0:
        err = p.stderr.decode("utf-8", "replace").strip().splitlines()
        return "fail", (err[-1] if err else f"exit {p.returncode}"), dt
    return "ok", p.stdout, dt


def fmt(x):
    return "NA" if x is None else f"{x:.4f}"


def ratio(m, r):
    return "NA" if m is None or r is None or r <= 0 else f"{m / r:.2f}"


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--rakupp-src", required=True, help="a Raku++ checkout (its tools/bench/ is timed)")
    ap.add_argument("--mutsu", default=os.environ.get("MUTSU_BIN", "target/release/mutsu"))
    ap.add_argument("--raku", default=os.environ.get("RAKU_BIN", "raku"))
    ap.add_argument("--rakupp", default=os.environ.get("RAKUPP_BIN", "rakupp"))
    ap.add_argument("--runs", type=int, default=7, help="timed runs per engine (default 7, as bench-ci.sh)")
    ap.add_argument("--timeout", type=float, default=300, help="seconds a correctness run may take")
    ap.add_argument("--slow", type=float, default=30,
                    help="a lane whose correctness run takes longer is not repeated (default 30s)")
    ap.add_argument("--only", action="append", default=[], help="time just this kernel (repeatable)")
    ap.add_argument("--status", help="write the per-kernel status TSV here")
    args = ap.parse_args()

    src = os.path.abspath(args.rakupp_src)
    bench = os.path.join(src, "tools", "bench")
    mutsu = os.path.abspath(args.mutsu) if os.sep in args.mutsu else args.mutsu
    raku_v, rakupp_v = version_of(args.raku), version_of(args.rakupp)
    have_raku, have_rakupp = raku_v != "NA", rakupp_v != "NA"
    status_rows = []

    for name, file, rat, needs in kernels(src):
        if args.only and name not in args.only:
            continue
        if needs:
            status_rows.append((name, "skipped", f"needs {needs}"))
            continue
        path = os.path.join(bench, file)
        ratfat = ["-I", os.path.join(bench, "lib"), "-MRatFat"] if rat == "fat" else []
        lanes = {"mutsu": [mutsu, *ratfat, path]}
        if have_raku:
            lanes["raku"] = [args.raku, *ratfat, path]
        if have_rakupp:
            lanes["rakupp"] = [args.rakupp, *([f"--rat={rat}"] if rat else []), path]

        # The correctness (and warm-up) round.
        gate = {k: run_once(cmd, args.timeout, bench) for k, cmd in lanes.items()}
        oracle = gate.get("raku")
        m_status, m_out, m_dt = gate["mutsu"]
        if m_status != "ok":
            st, detail = m_status, (m_out or "")[:200] if m_status == "fail" else f">{args.timeout:.0f}s"
        elif oracle is None or oracle[0] != "ok":
            st, detail = "no-oracle", "rakudo did not run"
        elif m_out != oracle[1]:
            st, detail = "mismatch", "stdout differs from rakudo"
        else:
            st, detail = "ok", f"{m_dt:.2f}s"

        times = {k: [] for k in lanes}
        timed = []
        for k, (s, _, dt) in gate.items():
            if s != "ok" or (k == "mutsu" and st not in ("ok", "no-oracle")):
                continue
            if dt > args.slow:
                times[k].append(dt)   # its one run is the figure
                if k == "mutsu":
                    st, detail = "slow", f"{dt:.1f}s, one run"
            else:
                timed.append(k)
        for _ in range(args.runs):
            for k in timed:
                s, _, dt = run_once(lanes[k], args.timeout, bench)
                if s == "ok":
                    times[k].append(dt)
        status_rows.append((name, st, detail))

        med = {k: statistics.median(v) if v else None for k, v in times.items()}
        m_med, m_min = med["mutsu"], (min(times["mutsu"]) if times["mutsu"] else None)
        r_med, p_med = med.get("raku"), med.get("rakupp")
        print("\t".join([f"{name}+jit", fmt(m_med), fmt(m_min), fmt(r_med), ratio(m_med, r_med),
                         str(args.runs), fmt(p_med), ratio(m_med, p_med), raku_v, rakupp_v]),
              flush=True)
        print(f"bench-rakupp-suite: {name}: {st} ({detail})", file=sys.stderr, flush=True)

    if args.status:
        with open(args.status, "w", encoding="utf-8") as f:
            for row in status_rows:
                f.write("\t".join(row) + "\n")


if __name__ == "__main__":
    main()
