#!/usr/bin/env python3
"""Run the RakuLaws suite on mutsu and compare it with the reference and the known failures.

RakuLaws (https://github.com/ash/RakuLaws, Artistic-2.0) states about 13,000 properties of
Raku and tries each on generated values. One seed gives the same values on every
implementation, so two runs can be compared law by law, and the `table` rows row by row.

    scripts/rakulaws.py run --engine target/release/mutsu --out tmp/rakulaws/mutsu
    scripts/rakulaws.py run --engine raku --out tmp/rakulaws/raku
    scripts/rakulaws.py report --ours tmp/rakulaws/mutsu --reference tmp/rakulaws/raku
    scripts/rakulaws.py check --ours tmp/rakulaws/mutsu
    scripts/rakulaws.py check --ours tmp/rakulaws/mutsu --reference tmp/rakulaws/raku --update

`run` fetches the suite at the pinned commit when it is missing, runs every law file (or only
the named sections or files, such as `S32-num` or `S32-num/sign`) and keeps each file's output
under --out. `report` prints the counts and what only mutsu breaks. `check` compares a run with
ci/rakulaws-known-failures.txt: it exits 1 when a law newly breaks or a listed one now holds.
Only the files that the run covered are checked, so a partial run can be checked too.

A law file that runs under load can break a law about threads or timing. Files whose run
timed out or lost results are run once more, alone, at the end; run a suspicious file again by
name, which replaces its output only.
"""

import argparse
import concurrent.futures
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SUITE_URL = "https://github.com/ash/RakuLaws"
SUITE_COMMIT = "0cfde2e81795bcd2576cb6519ad91f4160709798"
SEED = 20261219
KNOWN = ROOT / "ci" / "rakulaws-known-failures.txt"

# A law that never ends can also take all the memory, and the kernel would then kill others too.
# This bounds the resident memory: mutsu maps a large stack for each thread and touches little of
# it, so a limit on the mapped memory stopped laws that start many threads.
MEMORY_LIMIT = 6 << 30

RESULT = re.compile(r"(not )?ok (\d+) - (.*)$")
VALUES = re.compile(r" \(\d+ values\)$")


def ensure_suite(path):
    if not (path / "lib" / "Test" / "Laws.rakumod").exists():
        subprocess.run(["git", "clone", "--quiet", SUITE_URL, str(path)], check=True)
        subprocess.run(["git", "-C", str(path), "checkout", "--quiet", SUITE_COMMIT], check=True)
    head = subprocess.run(["git", "-C", str(path), "rev-parse", "HEAD"],
                          check=True, capture_output=True, text=True).stdout.strip()
    if head != SUITE_COMMIT:
        sys.exit(f"{path} is at {head}, not at the pinned {SUITE_COMMIT}")


def law_files(suite, names):
    files = sorted(f for d in suite.iterdir() if re.match(r"S\d\d", d.name)
                   for f in d.glob("*.raku"))
    if not names:
        return files
    names = [n.removesuffix(".raku").rstrip("/") for n in names]

    def wanted(f):
        name = law_name(f)
        return any(name == n or name.startswith(n + "/") for n in names)
    picked = [f for f in files if wanted(f)]
    if not picked:
        sys.exit("nothing matches " + " ".join(names))
    return picked


def law_name(f):
    return f"{f.parent.name}/{f.stem}"


def resident(pid):
    """The resident memory of a process in bytes; 0 when it is gone."""
    try:
        return int(Path(f"/proc/{pid}/statm").read_text().split()[1]) * os.sysconf("SC_PAGE_SIZE")
    except (OSError, IndexError):
        return 0


def stop_at_memory_limit(proc, stopped):
    """Kill the process group of `proc` and set `stopped` once it holds too much memory."""
    while proc.poll() is None:
        if resident(proc.pid) > MEMORY_LIMIT:
            stopped.set()
            os.killpg(proc.pid, signal.SIGKILL)
            return
        time.sleep(0.2)


def run_file(engine, suite, f, seed, timeout):
    """Run one law file in its own temporary directory; return its output and status."""
    with tempfile.TemporaryDirectory(prefix="rakulaws-") as tmp:
        env = dict(os.environ, LAWS_SEED=str(seed), LAWS_TABLE="1", TMPDIR=tmp)
        started = time.monotonic()
        proc = subprocess.Popen([engine, str(f)], cwd=suite, env=env, stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                start_new_session=True)
        too_big = threading.Event()
        watch = threading.Thread(target=stop_at_memory_limit, args=(proc, too_big), daemon=True)
        watch.start()
        try:
            out, _ = proc.communicate(timeout=timeout)
            status = proc.returncode
        except subprocess.TimeoutExpired:
            status = "timeout"
            os.killpg(proc.pid, signal.SIGKILL)
            out, _ = proc.communicate()
        watch.join()
        if too_big.is_set():
            status = "memory"
        return out, {"status": status, "seconds": round(time.monotonic() - started, 1)}


def parse(out):
    """The laws ({key: held}), the counterexamples, the table rows and whether the file ended.

    A law about printing can leave text without a line end, so the next numbered result is
    looked for anywhere in a line, as the suite's own runner does."""
    laws, details, tables = {}, {}, []
    seen = {}
    number, key, finished, planned = 1, None, False, None
    for line in out.decode("utf-8", "replace").split("\n"):
        at = line.find(f"ok {number} - ")
        if at >= 0:
            start = at - 4 if line[max(0, at - 4):at] == "not " else at
            m = RESULT.match(line[start:])
            held = m.group(1) is None
            name = VALUES.sub("", m.group(3)) if held else m.group(3)
            seen[name] = seen.get(name, 0) + 1
            key = name if seen[name] == 1 else f"{name} #{seen[name]}"
            laws[key] = held
            number += 1
        elif line.startswith("    ") and key is not None and not laws[key]:
            details.setdefault(key, []).append(line)
        elif line.startswith("T\t"):
            tables.append(line.split("\t", 3)[1:])
        elif re.match(r"# \d+ checks", line):
            finished = True
        elif m := re.match(r"1\.\.(\d+)$", line):
            planned = int(m.group(1))
    lost = planned - (number - 1) if planned is not None else 0
    return {"laws": laws, "details": details, "tables": tables,
            "finished": finished, "lost": lost}


def output_path(out, name):
    return out / (name + ".out")


def cmd_run(args):
    suite = args.suite.resolve()
    ensure_suite(suite)
    found = shutil.which(args.engine)
    if not found:
        sys.exit(f"no such engine: {args.engine}")
    engine = os.path.abspath(found)
    files = law_files(suite, args.names)
    args.out.mkdir(parents=True, exist_ok=True)
    meta_path = args.out / "run.json"
    meta = json.loads(meta_path.read_text()) if meta_path.exists() else {"files": {}}
    if meta["files"] and meta["seed"] != args.seed:
        sys.exit(f"{args.out} holds a run with seed {meta['seed']}; use another directory")
    meta.update(engine=engine, seed=args.seed, commit=SUITE_COMMIT)

    def one(f):
        out, info = run_file(engine, suite, f, args.seed, args.timeout)
        path = output_path(args.out, law_name(f))
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(out)
        return law_name(f), info, parse(out)

    # The first file alone, so that the parallel ones find Test::Laws already precompiled.
    again = []
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        results = [one(files[0])]
        for n, (name, info, got) in enumerate(
                (r for part in (results, pool.map(one, files[1:])) for r in part), 1):
            meta["files"][name] = info
            if not got["finished"] or got["lost"]:
                again.append(name)
            if n % 50 == 0 or n == len(files):
                print(f"{n} of {len(files)} files", flush=True)
                meta_path.write_text(json.dumps(meta, indent=1, sort_keys=True))
    if args.jobs > 1:
        for name in again:
            meta["files"][name] = one(suite / (name + ".raku"))[1]
    meta_path.write_text(json.dumps(meta, indent=1, sort_keys=True))
    print_counts(args.out.name, load(args.out))


def load(out):
    if not (out / "run.json").exists():
        sys.exit(f"{out} holds no run")
    meta = json.loads((out / "run.json").read_text())
    if meta["commit"] != SUITE_COMMIT:
        sys.exit(f"{out} was run with RakuLaws {meta['commit']}, not {SUITE_COMMIT}")
    runs = {}
    for name, info in sorted(meta["files"].items()):
        runs[name] = parse(output_path(out, name).read_bytes()) | info
    return runs


def broken(run):
    return {key for key, held in run["laws"].items() if not held}


def print_counts(label, runs):
    laws = sum(len(r["laws"]) for r in runs.values())
    bad = sum(len(broken(r)) for r in runs.values())
    unfinished = [n for n, r in runs.items() if not r["finished"] or r["lost"]]
    print(f"{label}: {laws} laws in {len(runs)} files, {bad} broken, "
          f"{len(unfinished)} files unfinished or with lost results")
    for name in unfinished:
        print(f"  {name}: status {runs[name]['status']}, {runs[name]['lost']} lost")


def cmd_report(args):
    ours, theirs = load(args.ours), load(args.reference)
    print_counts("ours", ours)
    print_counts("reference", theirs)
    only_ours = both = only_theirs = absent = rows = differing = 0
    for name in sorted(ours.keys() & theirs.keys()):
        a, b = ours[name], theirs[name]
        lines = []
        for key in sorted(a["laws"].keys() | b["laws"].keys(),
                          key=lambda k: list(b["laws"]).index(k) if k in b["laws"] else 1 << 30):
            x, y = a["laws"].get(key), b["laws"].get(key)
            if x is None and y:
                absent += 1
                lines.append(f"  no result: {key}")
            elif x is False and y is False:
                both += 1
            elif x is False:
                only_ours += 1
                lines.append(f"  broken: {key}" + ("" if y else " (no result on the reference)"))
                lines += a["details"].get(key, [])
            elif y is False:
                only_theirs += 1
        if len(a["tables"]) != len(b["tables"]):
            lines.append(f"  tables: {len(a['tables'])} rows, "
                         f"{len(b['tables'])} on the reference; not compared")
        else:
            rows += len(a["tables"])
            for p, q in zip(a["tables"], b["tables"]):
                if p != q:
                    differing += 1
                    lines.append(f"  table {' | '.join(p)}\n    reference: {' | '.join(q[1:])}")
        if lines:
            print(f"\n{name}")
            print("\n".join(lines))
    print(f"\nbroken only by ours {only_ours}, by both {both}, only by the reference {only_theirs}; "
          f"{absent} held by the reference gave no result; "
          f"{differing} of {rows} table rows differ")


def read_known():
    """{(file, law): note}; a note is `both` or an issue such as `#23483`."""
    known = {}
    for line in KNOWN.read_text().splitlines():
        if line and not line.startswith("#!"):
            note, name, key = line.split("\t", 2)
            known[name, key] = note
    return known


HEADER = """\
#! Laws of RakuLaws that mutsu breaks, checked by scripts/rakulaws.py check.
#! suite {commit}, seed {seed}
#! Columns (tab-separated): note, law file, law. A note is `both` when Rakudo breaks the law
#! too, else the issue of the cause (`-` when none is filed yet). A law that gave no result
#! because its file ended early is listed like a broken one.
"""


def cmd_check(args):
    ours = load(args.ours)
    theirs = load(args.reference) if args.reference else {}
    known = read_known() if KNOWN.exists() else {}
    now = set()
    for name, run in ours.items():
        now |= {(name, key) for key in broken(run)}
        # A law listed as failing, or held by the reference, that gave no result still fails.
        expected = {k for n, k in known if n == name} | theirs.get(name, {"laws": {}})["laws"].keys()
        if not run["finished"] or run["lost"]:
            now |= {(name, key) for key in expected if key not in run["laws"]}
    if args.update:
        if not theirs:
            sys.exit("--update needs --reference, to tell which laws Rakudo breaks too")
        kept = {k: v for k, v in known.items() if k[0] not in ours}
        for name, key in now:
            both = theirs.get(name, {"laws": {}})["laws"].get(key) is False
            old = known.get((name, key), "-")
            kept[name, key] = "both" if both else "-" if old == "both" else old
        body = "".join(f"{note}\t{name}\t{key}\n" for (name, key), note in sorted(kept.items()))
        KNOWN.write_text(HEADER.format(commit=SUITE_COMMIT, seed=SEED) + body)
        print(f"{len(kept)} known failures written to {KNOWN.relative_to(ROOT)}")
        return
    listed = {k for k in known if k[0] in ours}
    for name, key in sorted(now - listed):
        both = theirs.get(name, {"laws": {}})["laws"].get(key) is False
        print(f"newly broken{' (by the reference too)' if both else ''}: {name}: {key}")
        print("\n".join(ours[name]["details"].get(key, [])))
    for name, key in sorted(listed - now):
        print(f"now holds, remove it from the list: {name}: {key}")
    print(f"{len(now - listed)} newly broken, {len(listed - now)} now hold, "
          f"{len(now & listed)} known failures")
    if now != listed:
        sys.exit(1)


def main():
    parser = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = parser.add_subparsers(required=True)
    p = sub.add_parser("run", help="run the suite on one implementation")
    p.add_argument("names", nargs="*", help="sections or files; all when none is given")
    p.add_argument("--engine", default=str(ROOT / "target/release/mutsu"))
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--suite", type=Path, default=ROOT / "tmp/rakulaws/suite")
    p.add_argument("--seed", type=int, default=SEED)
    p.add_argument("--jobs", type=int, default=max(1, (os.cpu_count() or 2) // 2))
    p.add_argument("--timeout", type=float, default=300, help="seconds for one law file")
    p.set_defaults(func=cmd_run)
    p = sub.add_parser("report", help="compare a run with one on the reference")
    p.add_argument("--ours", type=Path, required=True)
    p.add_argument("--reference", type=Path, required=True)
    p.set_defaults(func=cmd_report)
    p = sub.add_parser("check", help="compare a run with the known failures")
    p.add_argument("--ours", type=Path, required=True)
    p.add_argument("--reference", type=Path)
    p.add_argument("--update", action="store_true", help="rewrite the list from this run")
    p.set_defaults(func=cmd_check)
    args = parser.parse_args()
    args.func(args)


if __name__ == "__main__":
    main()
