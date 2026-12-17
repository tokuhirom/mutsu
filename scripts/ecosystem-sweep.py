#!/usr/bin/env python3
"""ecosystem-sweep.py — measure mutsu against rakudo, one distribution at a time.

Runs each zef distribution's own test suite under BOTH interpreters, with the
same sources, the same `-I` list, the same working directory and the same
timeout, and records both sides per test file. rakudo is the denominator: a file
rakudo does not pass cleanly is excluded from the KPI, never charged to mutsu.

Decisions: docs/adr/0085-ecosystem-testsuite-parity-measurement.md
Operations: docs/ecosystem-parity.md   Tracking issue: #7785

The records under ecosystem/dists/ (and the summary, history and index
snapshot beside them) are not on `main`: they live on the `ecosystem-data`
branch, which only .github/workflows/ecosystem-sweep.yml writes. Run
`scripts/ecosystem-ledger.sh pull` to put them here; a local re-measure updates
that gitignored copy and nothing else.

A bulk selection (--all / --prefix / --status / --stale) skips whatever
ecosystem/exclude.txt lists -- distributions already confirmed permanently
unfixable. --only <name> always measures the name given, exclude list or not.

A file whose failure matches an entry of ecosystem/accepted-divergences.toml
exactly is graded `accepted` and left out of the KPI (ADR-0130). --regrade
re-applies that list to the stored records without measuring anything.

    scripts/ecosystem-sweep.py --only String::Utils
    scripts/ecosystem-sweep.py --prefix A --jobs 8
    scripts/ecosystem-sweep.py --all --jobs 8
    scripts/ecosystem-sweep.py --rollup
    scripts/ecosystem-sweep.py --regrade

Env: MUTSU_BIN (default target/release/mutsu), RAKU_BIN (default raku),
MUTSU_ECO_HOST (what `measured.host` records; default `<uname>-<machine>`).
"""

from __future__ import annotations

import argparse
import collections
import concurrent.futures
import datetime as dt
import json
import os
import re
import subprocess
import sys
import tempfile
import threading
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ecosystem_common as eco  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DATA_DIR = os.path.join(REPO, "ecosystem")
DISTS_DIR = os.path.join(DATA_DIR, "dists")
EXCLUDE_LIST = os.path.join(DATA_DIR, "exclude.txt")
ACCEPTED_LIST = os.path.join(DATA_DIR, "accepted-divergences.toml")
OVERRIDE_LIST = os.path.join(DATA_DIR, "file-overrides.txt")
SCHEMA = 1
HARNESS = 4

# How much more time the one retry after a timeout gets. See measure().
TIMEOUT_RETRY_FACTOR = 2

# `use Test` must reach the vendored upstream Test.rakumod on both sides, or the
# two are counting `ok` lines emitted by different harnesses. The module exports
# its own MONKEY-SEE-NO-EVAL, which no reimplementation ever had -- the same
# decisive probe t/tooling/vendored-real-test-module.t uses.
TEST_PROBE = 'use Test; plan 1; is MONKEY-SEE-NO-EVAL(), 1, "vendored Test"'

# Two locks, deliberately: `log()` takes the print lock, so anything that holds
# a lock across a `log()` call must hold a DIFFERENT one. A single shared
# `threading.Lock` here deadlocked every `--jobs > 1` run the moment the first
# worker finished.
_print_lock = threading.Lock()
_tally_lock = threading.Lock()

# Every interpreter run takes this gate: shared, so `--jobs N` runs overlap, or
# alone for a file `ecosystem/file-overrides.txt` marks `alone`.
_run_gate = eco.RunGate()
_active_args = None


def log(msg):
    with _print_lock:
        print(msg, file=sys.stderr, flush=True)


def include_paths(roots: list[str], workdir: str) -> list[str]:
    """Build one -I list for both interpreters, including META6 provides."""
    libs = []
    for pos, lib_root in enumerate(roots):
        overlay = eco.provides_overlay(
            lib_root, os.path.join(workdir, "provides", str(pos)))
        if overlay:
            libs += ["-I", overlay]
        libs += ["-I", os.path.join(lib_root, "lib")]
    return libs


# --- running -----------------------------------------------------------------

def run(cmd, cwd, timeout, sandbox, sbx_home, writable=(), cache_dir=None):
    """One interpreter run. Returns (returncode, combined output)."""
    interp_dir = os.path.dirname(cmd[0]) if os.sep in cmd[0] else ""
    if sandbox:
        cmd = eco.sandbox_wrap(cmd, cwd, sbx_home, writable=writable,
                               cache_dir=cache_dir)
    # MUTSU_FUDGE is roast-only: with it set, a stray `#?rakudo skip` comment in
    # a distribution would silently drop the next statement.
    env = {k: v for k, v in os.environ.items() if k != "MUTSU_FUDGE"}
    # The baseline is rakudo's RakuAST frontend (its default; docs/ecosystem-parity.md).
    # Pin it so a caller's RAKUDO_RAKUAST=0 cannot turn a legacy-only distribution,
    # which mutsu does not have to run, into a baseline. mutsu ignores the variable.
    env["RAKUDO_RAKUAST"] = "1"
    # `$*EXECUTABLE-NAME` is the interpreter's basename on both sides, so a suite
    # that does `run($*EXECUTABLE-NAME, ...)` needs that interpreter on PATH. raku
    # is; a MUTSU_BIN under target/ is not, and such a suite failed on mutsu only.
    if interp_dir:
        env["PATH"] = interp_dir + os.pathsep + env.get("PATH", "")
    try:
        proc = subprocess.run(cmd, capture_output=True, text=True, errors="replace",
                              timeout=timeout, cwd=cwd, env=env)
        return proc.returncode, proc.stdout + proc.stderr
    except subprocess.TimeoutExpired:
        return None, "SWEEP-TIMEOUT"


def side_result(rc, out, secs):
    plan, ok, notok, todo, skip = eco.parse_tap(out)
    verdict = "timeout" if out == "SWEEP-TIMEOUT" else eco.tap_verdict(out, rc)
    side = {"verdict": verdict, "plan": plan, "ok": ok, "nok": notok,
            "todo": todo, "skip": skip, "secs": round(secs, 2)}
    if verdict != "pass":
        detail = (eco.first_failing_assertion(out) if verdict == "fail"
                  else eco.first_error_line(out))
        if detail:
            side["first_failure"] = detail
    return side


def measure(cmd, cwd, timeout, sandbox, sbx_home, writable, attempts,
            cache_dir=None):
    """Run a file, retrying only when it did not pass.

    A suite that flakes must not move the KPI, and retrying everything would
    triple the cost of a green corpus -- so the retry is spent only where the
    answer was not already 'pass'. Returns (side, flaky).

    A timeout is the one verdict a same-budget retry can never learn anything
    from. A genuine hang hangs again; and a file whose own runtime sits at the
    budget is phase-locked into timing out again, because the thing that
    decides its runtime also decides when the previous attempt ended.
    DateTime::React's `t/01-basic.t` is the worked example: it sleeps until two
    minute rollovers have fired, so it runs for `121 - second-of-minute`
    seconds and therefore *always* ends at second-of-minute 1 -- which makes
    every following run of it start at the one phase where it needs ~120.1s,
    just over the default budget. Measured end-to-end, the file passes 8/8
    under both interpreters; the sweep was throwing that away three times in a
    row and stamping the survivor `flaky`.

    So the first timeout buys a single retry at TIMEOUT_RETRY_FACTOR times the
    budget, and does not itself count towards `flaky`: until a longer run has
    disproved it, a timeout is a statement about the budget, not about the
    file. If the longer run passes, the file was never non-deterministic, only
    slower than the default. If it times out too, that is believed and the loop
    stops -- so a real hang costs no more wall clock than the two same-budget
    retries this replaces.
    """
    best = None
    verdicts = set()
    budget = timeout
    for _ in range(attempts):
        start = dt.datetime.now()
        rc, out = run(cmd, cwd, budget, sandbox, sbx_home, writable, cache_dir)
        side = side_result(rc, out, (dt.datetime.now() - start).total_seconds())
        timed_out = side["verdict"] == "timeout"
        budget_limited = timed_out and budget == timeout and attempts > 1
        if not budget_limited:
            verdicts.add(side["verdict"])
        # A budget-limited timeout is the weakest verdict there is, so any
        # later attempt -- a pass, or a `die` that says what actually broke --
        # replaces it.
        if best is None or side["verdict"] == "pass" or best["verdict"] == "timeout":
            best = side
        if side["verdict"] == "pass":
            break
        if timed_out:
            if not budget_limited:
                break
            budget = timeout * TIMEOUT_RETRY_FACTOR
    return best, len(verdicts) > 1


def compare(raku, mutsu):
    if raku["verdict"] != "pass":
        return "no_baseline"
    if mutsu["verdict"] == "pass":
        return "parity"
    if mutsu["verdict"] == "fail":
        return "partial"
    return "regression"


def grade_file(dist, entry, accepted):
    """`entry["cmp"]` for one measured file: `compare()`'s verdict, `no_baseline`
    for a flaky one, or `accepted` when mutsu fails it in exactly the shape an
    `accepted-divergences.toml` entry records. Recomputed from the stored sides
    alone, so `--regrade` and a fresh measurement always agree."""
    if "mutsu" not in entry or entry.get("flaky"):
        return "no_baseline"
    cmp = compare(entry["raku"], entry["mutsu"])
    if cmp in ("partial", "regression") and eco.accepted_entry(
            accepted, dist, entry["path"], entry["mutsu"]):
        return "accepted"
    return cmp


# --- one distribution --------------------------------------------------------

def sweep_dist(name, index, opts, bundled) -> dict:
    """Measure one distribution and return its record."""
    record = {
        "schema": SCHEMA, "dist": name,
        **({"dataset": "rea-only-v1"} if opts.rea_only else {}),
        "version": (index.dists[name].get("version") or "?"),
        "source": {"index": source_index(index, name), "url": index.url(name)},
        "measured": {
            "date": dt.date.today().isoformat(),
            "mutsu_commit": opts.mutsu_commit, "mutsu_version": opts.mutsu_version,
            "raku_version": opts.raku_version, "raku_backend": opts.raku_backend,
            "host": opts.host, "sandbox": "bwrap" if opts.sandbox else "none",
            # How many chances each side got. A record measured at 1 has no
            # flake protection, so it is weaker evidence than one at 3 -- say so
            # in the record rather than leaving the reader to guess.
            "attempts": opts.attempts,
            "harness": HARNESS,
        },
        "files": [],
    }

    resolved, unresolved = index.closure(name)
    record["deps"] = {"mode": "flat-closure", "resolved": resolved,
                      "unresolved": unresolved, "bundled_would_supply": []}
    if unresolved:
        # ADR-0085 D5: run on neither side rather than let mutsu's bundled
        # batteries supply what rakudo lacks -- that would raise the KPI with no
        # compatibility improving. What the bundle *would* have supplied is
        # recorded here as a batteries statistic instead.
        record["deps"]["bundled_would_supply"] = sorted(set(unresolved) & bundled)
        record["status"] = "blocked_dep"
        record["totals"] = empty_totals()
        return record

    workdir = tempfile.mkdtemp(prefix="ecosweep-", dir=opts.tmp_root)
    try:
        root = prepare(name, index, workdir, opts, resolved)
        if root is None:
            record["status"] = "skipped"
            record["note"] = "no META6.json in the tarball"
            record["totals"] = empty_totals()
            return record
        meta = eco.read_meta6(root) or {}
        record["version"] = meta.get("version", record["version"])
        record["axis"] = eco.source_axis(root)

        roots = [root]
        for dep in resolved:
            dep_root = opts.dep_roots.get(dep)
            if dep_root:
                roots.append(dep_root)
        libs = include_paths(roots, workdir)

        sbx_home = os.path.join(workdir, "sbxhome")
        os.makedirs(sbx_home, exist_ok=True)
        # Each interpreter gets its own private cache. The test files in one
        # distribution share it; another distribution gets a fresh workdir.
        mutsu_cache = os.path.join(workdir, "mutsu-cache")
        raku_cache = os.path.join(workdir, "raku-cache")
        os.mkdir(mutsu_cache, 0o700)
        os.mkdir(raku_cache, 0o700)
        common = dict(cwd=root, timeout=opts.timeout, sandbox=opts.sandbox,
                      sbx_home=sbx_home, writable=(root,))

        # Load probe, both sides. A module rakudo cannot load either is not a
        # mutsu finding -- the standing rule is to check raku before calling
        # anything a mutsu bug.
        record["load"] = {}
        blocked = False
        for module in sorted(meta.get("provides") or {}):
            probe = ["-e", f"use {module}; exit 0"]
            with _run_gate.shared():
                m_rc, m_out = run([opts.mutsu] + libs + probe,
                                  cache_dir=mutsu_cache, **common)
                # Both interpreters must get the same untimed load warmup. The
                # old conditional rakudo probe made the first file cold on
                # rakudo but warm on mutsu whenever mutsu loaded successfully.
                r_rc, _r_out = run([opts.raku] + libs + probe,
                                   cache_dir=raku_cache, **common)
            if m_rc == 0:
                record["load"][module] = "ok"
                continue
            if r_rc != 0:
                record["load"][module] = "raku_also_fails"
            else:
                record["load"][module] = eco.first_error_line(m_out) or "load failed"
                blocked = True
        if blocked:
            record["status"] = "blocked_load"
            record["totals"] = empty_totals()
            return record

        tests = eco.find_test_files(root, include_xt=opts.include_xt)
        if opts.max_files:
            tests = tests[:opts.max_files]
        for path in tests:
            rel = os.path.relpath(path, root)
            # A known-slow file listed in ecosystem/file-overrides.txt gets a
            # longer budget or the runner to itself -- on both sides alike.
            override = getattr(opts, "file_overrides", {}).get((name, rel))
            file_common = dict(common)
            if override:
                file_common["timeout"] = override.budget(opts.timeout)
            gate = (_run_gate.alone() if override and override.alone
                    else _run_gate.shared())
            with gate:
                # Both sides get the same retry budget. Giving mutsu three
                # chances at a file the baseline got one is not a fair
                # comparison, even though the asymmetry would only ever shrink
                # the denominator.
                raku, raku_flaky = measure([opts.raku] + libs + [path],
                                           attempts=opts.attempts,
                                           cache_dir=raku_cache, **file_common)
                mutsu = flaky = None
                if raku["verdict"] == "pass":
                    mutsu, flaky = measure([opts.mutsu] + libs + [path],
                                           attempts=opts.attempts,
                                           cache_dir=mutsu_cache, **file_common)
            extra = {"override": override.as_record()} if override else {}
            if mutsu is None:
                record["files"].append({"path": rel, "raku": raku,
                                        "cmp": "no_baseline", **extra})
                continue
            entry = {"path": rel, "raku": raku, "mutsu": mutsu, **extra}
            if flaky or raku_flaky:
                entry["flaky"] = True
            entry["cmp"] = grade_file(name, entry, opts.accepted)
            record["files"].append(entry)
    finally:
        eco.rmtree(workdir)

    record["totals"] = totals_of(record["files"])
    record["status"] = status_of(record["totals"])
    return record


def prepare(name, index, workdir, opts, resolved):
    """Extract the distribution under test into a throwaway directory, and every
    dependency into the shared extract cache (they are read-only and reused)."""
    url = index.url(name)
    if not url:
        return None
    root = eco.extract_dist(eco.fetch_tarball(url, opts.tarball_cache),
                            os.path.join(workdir, "dist"))
    for dep in resolved:
        if dep in opts.dep_roots:
            continue
        dep_url = index.url(dep)
        if not dep_url:
            continue
        target = os.path.join(opts.extract_cache, re.sub(r"[^A-Za-z0-9._-]", "_", dep))
        with opts.dep_lock:
            if dep not in opts.dep_roots:
                marker = os.path.join(target, ".ok")
                if os.path.isdir(target) and os.path.exists(marker):
                    with open(marker, encoding="utf-8") as fh:
                        opts.dep_roots[dep] = fh.read().strip()
                else:
                    eco.rmtree(target)
                    dep_root = eco.extract_dist(
                        eco.fetch_tarball(dep_url, opts.tarball_cache), target)
                    if dep_root:
                        with open(marker, "w", encoding="utf-8") as fh:
                            fh.write(dep_root)
                        opts.dep_roots[dep] = dep_root
    return root


def empty_totals():
    return {"baseline_files": 0, "parity_files": 0, "regressed_files": 0,
            "baseline_assertions": 0, "mutsu_assertions": 0}


def totals_of(files):
    t = empty_totals()
    for f in files:
        # `accepted` is out of the denominator like `no_baseline`: rakudo's
        # pass rests on behaviour the project decided not to copy (ADR-0130).
        if f["cmp"] in ("no_baseline", "accepted"):
            continue
        t["baseline_files"] += 1
        t["baseline_assertions"] += f["raku"]["ok"]
        t["mutsu_assertions"] += min(f["mutsu"]["ok"], f["raku"]["ok"])
        if f["cmp"] == "parity":
            t["parity_files"] += 1
        else:
            t["regressed_files"] += 1
    return t


def status_of(t):
    if t["baseline_files"] == 0:
        return "no_baseline"
    if t["parity_files"] == t["baseline_files"]:
        return "green"
    if t["parity_files"] == 0:
        return "red"
    return "partial"


# --- the record store --------------------------------------------------------

def shard_of(name):
    first = name[0].upper()
    return first if first.isalpha() and first.isascii() else "_"


def record_path(name):
    # The filename mapping lives in ecosystem_common (with its own self-test):
    # a name that reaches the filesystem unescaped can fail an artifact upload
    # and take a whole shard's measurements with it.
    # `--output-dir` is always defined on the parsed args (default None), so a
    # getattr default never applies: a canonical run must fall back on None.
    root = getattr(_active_args, "output_dir", None) or DISTS_DIR
    return os.path.join(root, shard_of(name), eco.record_filename(name))


def write_record(record):
    path = record_path(record["dist"])
    os.makedirs(os.path.dirname(path), exist_ok=True)
    text = json.dumps(record, indent=2, sort_keys=True, ensure_ascii=False) + "\n"
    # Date-granular provenance means an unchanged same-day re-run is a no-op in
    # git rather than churn (ADR-0085 D7).
    if os.path.exists(path):
        with open(path, encoding="utf-8") as fh:
            if fh.read() == text:
                return False
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(text)
    return True


def load_records():
    # The implementation lives in ecosystem_common so that the rollup and
    # ecosystem-tickets.py cannot disagree about what the corpus is.
    return eco.load_records(DISTS_DIR)


def write_index_snapshot(index, args):
    """Record which ecosystem index this run drew from -- corpus runs only.

    `index-snapshot.json` is provenance for the ledger as a WHOLE: "the records
    beside me were resolved against this fez/REA snapshot". A targeted run
    re-measures one or a handful of distributions, so rewriting it would date
    the entire corpus to today's index on the strength of a single record --
    the same failure mode `.github/workflows/ecosystem-sweep.yml` avoids by
    pinning one index across its shards. It also puts an unrelated file in a
    bug-fix PR's diff, where a reviewer reads it as a corpus refresh.

    So an `--only` run never touches it, and `--no-index-snapshot` extends that
    to any other selection (a `--status` / `--stale` re-measure after a fix has
    exactly the same problem). `--dry-run` writes nothing at all, this file
    included -- "resolve and print the plan" is not a measurement.
    """
    if args.no_index_snapshot or args.only or args.dry_run:
        why = ("--no-index-snapshot" if args.no_index_snapshot
               else "targeted --only run" if args.only else "--dry-run")
        log(f"index-snapshot.json: left unchanged ({why})")
        return
    with open(os.path.join(DATA_DIR, "index-snapshot.json"), "w", encoding="utf-8") as fh:
        json.dump({"fetched": dt.date.today().isoformat(), **index.snapshot}, fh,
                  indent=2, sort_keys=True)
        fh.write("\n")


def regrade():
    """Re-grade every stored record against accepted-divergences.toml and
    rewrite the ones whose grades moved. Nothing is measured: an entry added
    (or removed) takes effect on the ledger in the same PR that decides it,
    instead of waiting for the next sweep of that distribution."""
    accepted = eco.load_accepted(ACCEPTED_LIST)
    changed = []
    for record in load_records():
        files = record.get("files") or []
        if not files or record.get("status") in ("blocked_dep", "blocked_load", "skipped"):
            continue
        for f in files:
            f["cmp"] = grade_file(record["dist"], f, accepted)
        record["totals"] = totals_of(files)
        record["status"] = status_of(record["totals"])
        if write_record(record):
            changed.append(record["dist"])
    for dist in changed:
        log(f"regraded: {dist}")
    log(f"{len(changed)} record(s) changed")
    return changed


# --- rollup ------------------------------------------------------------------

def rollup(append_history=False, previous_ref=None):
    records = load_records()
    if not records:
        sys.exit(f"no records under {DISTS_DIR} — run a sweep first")
    by_status = collections.Counter(r["status"] for r in records)
    accepted = sum(1 for r in records for f in r.get("files", [])
                   if f.get("cmp") == "accepted")
    exclude = eco.load_exclude(EXCLUDE_LIST)
    # The KPI itself is eco.kpi(), shared with gen-ecosystem-manifest.py so the
    # site page and this summary publish one definition.
    numbers = eco.kpi(records, exclude)

    summary = {
        "schema": SCHEMA,
        "generated": dt.date.today().isoformat(),
        # The UTC instant of this rollup, which the site shows as the
        # measurement time. It lives here and not in the records: ADR-0085 D7
        # keeps each record's timestamp day-granular so a same-day re-run
        # rewrites no record, whereas this file is regenerated on every rollup.
        "generated_at": dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "distributions": len(records),
        # Every record's own status, excluded distributions included (the
        # history row's `measured` / `blocked_dep` read this).
        "status": dict(sorted(by_status.items())),
        # The status table as summary.md shows it: in-scope records by status,
        # and the exclude.txt ones on a row of their own.
        "status_table": status_rows(records, exclude),
        **numbers,
        "accepted_files": accepted,
    }
    os.makedirs(DATA_DIR, exist_ok=True)
    with open(os.path.join(DATA_DIR, "summary.json"), "w", encoding="utf-8") as fh:
        json.dump(summary, fh, indent=2, sort_keys=True)
        fh.write("\n")
    write_summary_md(summary, records, regressed_since(records, previous_ref))
    if append_history:
        append_history_row(summary, records)
    render_chart()
    return summary


# The status-table row that counts the exclude.txt distributions.
EXCLUDED_ROW = "excluded"


def status_rows(records, exclude) -> list[list]:
    """The rollup's status table: `[status, count]` for every in-scope record,
    by status, then one `[EXCLUDED_ROW, count]` row for the distributions
    `exclude.txt` lists, whatever their own status. An excluded record is
    counted only there, so its frozen old status (a `red` the project decided
    never to support) does not read as a failing distribution. The KPI is
    `eco.kpi()`'s and does not change."""
    in_scope = collections.Counter()
    excluded = 0
    for r in records:
        if eco.is_excluded(exclude, r.get("dist"), r.get("version")):
            excluded += 1
        else:
            in_scope[r["status"]] += 1
    rows = [[status, count] for status, count in sorted(in_scope.items())]
    if excluded:
        rows.append([EXCLUDED_ROW, excluded])
    return rows


def regressed_since(records, previous_ref=None):
    """`eco.regressions()` of the records on disk against the ledger commit they
    replace, or None when that commit is not available here.

    The base is `previous_ref` if given, else the `ecosystem-data` commit the
    ledger on disk was materialized from (`ecosystem/.ledger-ref`). In the
    sweep's `collect` job that is the ledger tip before this run's records were
    applied, so the list is exactly what this sweep made worse; after a plain
    `ecosystem-ledger.sh pull` it is empty until a local re-measurement or
    `--regrade` changes a record.
    """
    ref = previous_ref or eco.ledger_stamp(REPO)
    previous = eco.ledger_records_at(REPO, ref) if ref else None
    if previous is None:
        return None
    return eco.regressions(previous, {r["dist"]: r for r in records})


def regressed_md(regressed) -> list[str]:
    """summary.md's "Regressed since the previous ledger" section."""
    lines = ["## Regressed since the previous ledger", "",
             "Distributions measured at the same version in the ledger commit this",
             "rollup replaces that got a worse status, or a baseline file that",
             "lost parity (a file rakudo now fails is not counted), and green",
             "distributions whose new release is not green. Every failing",
             "distribution, regressed or not, also has an `eco-sweep` issue",
             "(scripts/ecosystem-sweep-issues.py).", ""]
    if regressed is None:
        return lines + ["_The previous ledger commit is not available here._"]
    out = []
    for dist, version, was, now, files in regressed:
        line = f"- `{dist}` {version}: {was} → {now}"
        if files:
            shown = ", ".join(f"`{f}`" for f in files[:3])
            more = ", …" if len(files) > 3 else ""
            line += (f" ({len(files)} file{'s' if len(files) != 1 else ''} "
                     f"lost parity: {shown}{more})")
        out.append(line)
    return lines + (out or ["_None._"])


def write_summary_md(summary, records, regressed=None):
    lines = [
        "# Ecosystem parity — summary",
        "",
        "<!-- GENERATED by scripts/ecosystem-sweep.py --rollup. Do not edit. -->",
        "",
        f"Generated {summary['generated']} from `ecosystem/dists/`. Method and metric",
        "definitions: [docs/ecosystem-parity.md](../docs/ecosystem-parity.md).",
        "",
        "| metric | value |",
        "|---|---|",
        f"| **dist parity** (published headline) | **{summary['dist_parity']}%** "
        f"({summary['green_distributions']}/{summary['graded_distributions']}) |",
        f"| file parity | {summary['file_parity']}% "
        f"({summary['parity_files']}/{summary['baseline_files']}) |",
        f"| assertion parity | {summary['assertion_parity']}% |",
        f"| accepted divergences (out of the KPI, ADR-0130) | "
        f"{summary['accepted_files']} file(s) |",
        f"| out-of-scope distributions (`exclude.txt`, out of the KPI) | "
        f"{len(summary['excluded_dists'])} |",
        "",
        "| status | distributions |",
        "|---|---|",
    ]
    for status, count in summary["status_table"]:
        label = (f"`{status}`" if status != EXCLUDED_ROW
                 else "out of scope (`exclude.txt`, any status)")
        lines.append(f"| {label} | {count} |")
    lines += [""] + regressed_md(regressed)
    lines += ["", "## Distributions", "",
              "| distribution | version | status | baseline files passed |", "|---|---|---|---|"]
    for r in sorted(records, key=lambda r: r["dist"].lower()):
        t = r["totals"]
        passed = f"{t['parity_files']}/{t['baseline_files']}" if t["baseline_files"] else "—"
        lines.append(f"| `{r['dist']}` | {r['version']} | {r['status']} | {passed} |")
    with open(os.path.join(DATA_DIR, "summary.md"), "w", encoding="utf-8") as fh:
        fh.write("\n".join(lines) + "\n")


def append_history_row(summary, records):
    path = os.path.join(DATA_DIR, "history.tsv")
    columns = ["date", "mutsu_commit", "raku_version", "dists", "measured",
               "blocked_dep", "baseline_files", "parity_files", "file_parity",
               "assertion_parity", "dist_parity"]
    latest = max(records, key=lambda r: r["measured"]["date"])["measured"]
    row = {
        "date": summary["generated"],
        "mutsu_commit": latest["mutsu_commit"], "raku_version": latest["raku_version"],
        "dists": summary["distributions"],
        "measured": summary["distributions"] - summary["status"].get("blocked_dep", 0),
        "blocked_dep": summary["status"].get("blocked_dep", 0),
        "baseline_files": summary["baseline_files"], "parity_files": summary["parity_files"],
        "file_parity": summary["file_parity"], "assertion_parity": summary["assertion_parity"],
        "dist_parity": summary["dist_parity"],
    }
    exists = os.path.exists(path)
    with open(path, "a", encoding="utf-8") as fh:
        if not exists:
            fh.write("\t".join(columns) + "\n")
        fh.write("\t".join(str(row[c]) for c in columns) + "\n")


def render_chart():
    history = os.path.join(DATA_DIR, "history.tsv")
    if not os.path.exists(history):
        return
    subprocess.run([sys.executable, os.path.join(REPO, "scripts", "plot-ecosystem-history.py"),
                    history, os.path.join(DATA_DIR, "history.svg")], check=False)


# --- preflight ---------------------------------------------------------------

def preflight(args):
    mutsu = os.path.abspath(os.environ.get("MUTSU_BIN", "target/release/mutsu"))
    raku = os.environ.get("RAKU_BIN", "raku")
    if not os.path.exists(mutsu):
        sys.exit(f"mutsu binary not found: {mutsu} (build it or set MUTSU_BIN)")
    if os.environ.get("MUTSU_FUDGE"):
        sys.exit("MUTSU_FUDGE is set; it is roast-only and would drop statements. Unset it.")

    def probe(binary):
        p = subprocess.run([binary, "-e", TEST_PROBE], capture_output=True, text=True,
                           timeout=120, cwd=REPO)
        return "ok 1 - vendored Test" in p.stdout

    if not probe(mutsu):
        sys.exit("mutsu did not answer `use Test` with the vendored Test.rakumod "
                 "(ADR-0085 D8) — refusing to publish a flattered number")
    if not probe(raku):
        sys.exit(f"the rakudo oracle at {raku!r} is not usable — install it "
                 "(.agents/skills/install-raku/install-raku.sh)")

    version = subprocess.run([raku, "-e", "print $*RAKU.compiler.version"],
                             capture_output=True, text=True).stdout.strip()
    backend = subprocess.run([raku, "-e", "print $*VM.name ~ ' ' ~ $*VM.version"],
                             capture_output=True, text=True).stdout.strip()
    commit = subprocess.run(["git", "-C", REPO, "rev-parse", "--short", "HEAD"],
                            capture_output=True, text=True).stdout.strip()
    mutsu_version = subprocess.run([mutsu, "--version"], capture_output=True,
                                   text=True).stdout.strip().split()[-1]

    sandbox = args.sandbox != "none"
    if sandbox and not eco.have_bwrap():
        sys.exit("bwrap not found. A corpus sweep runs unaudited test suites and is not "
                 "supported unsandboxed: apt-get install bubblewrap (or --sandbox none "
                 "for a single distribution you already trust).")
    if not sandbox and not (args.only or args.dry_run):
        sys.exit("--sandbox none is for a single --only distribution, never a corpus sweep")

    args.mutsu, args.raku = mutsu, raku
    args.raku_version, args.raku_backend = version, backend
    args.mutsu_commit, args.mutsu_version = commit, mutsu_version
    # `measured.host` exists so a number produced on another machine is
    # identifiable rather than quietly mixed in (ADR-0085 D7/D9). uname alone
    # cannot do that job -- a hosted runner and the maintainer's box are both
    # `linux-x86_64` -- so MUTSU_ECO_HOST lets the caller name the machine, and
    # .github/workflows/ecosystem-sweep.yml sets it to the runner it ran on.
    args.host = (os.environ.get("MUTSU_ECO_HOST")
                 or f"{os.uname().sysname.lower()}-{os.uname().machine}")
    args.sandbox = sandbox
    args.tarball_cache = os.path.join(eco.CACHE_DIR, "tarballs")
    args.extract_cache = os.path.join(eco.CACHE_DIR, "deps")
    args.tmp_root = os.path.join(eco.CACHE_DIR, "run")
    os.makedirs(args.extract_cache, exist_ok=True)
    os.makedirs(args.tmp_root, exist_ok=True)
    args.dep_roots = {}
    args.dep_lock = threading.Lock()
    args.accepted = eco.load_accepted(ACCEPTED_LIST)
    return args


def select(index, args):
    if args.only:
        # A named legacy REA distribution is measurable even though the
        # automatic corpus consists only of fez targets.
        missing = [n for n in args.only if n not in index.dists]
        for n in missing:
            log(f"warning: {n} is not in the index")
        return [n for n in args.only if n in index.dists]
    names = sorted(index.targets)
    excluded = eco.load_exclude(EXCLUDE_LIST)
    if excluded:
        before = len(names)
        names = [n for n in names
                 if not eco.is_excluded(excluded, n, index.targets[n].get("version"))]
        if before != len(names):
            log(f"excluding {before - len(names)} distribution(s) listed in "
                f"ecosystem/exclude.txt (use --only to measure one anyway)")
    if args.prefix:
        names = [n for n in names if shard_of(n) == args.prefix.upper()]
    if args.status:
        keep = []
        for n in names:
            path = record_path(n)
            if os.path.exists(path):
                with open(path, encoding="utf-8") as fh:
                    if json.load(fh)["status"] == args.status:
                        keep.append(n)
        names = keep
    if args.stale:
        keep = []
        for n in names:
            path = record_path(n)
            if not os.path.exists(path):
                keep.append(n)
                continue
            with open(path, encoding="utf-8") as fh:
                m = json.load(fh)["measured"]
            if m["mutsu_commit"] != args.mutsu_commit or m["raku_version"] != args.raku_version:
                keep.append(n)
        names = keep
    return names


def source_index(index, name):
    return "fez" if name in index.fez_names else "rea"


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--only", action="append", default=[], help="measure these distributions")
    ap.add_argument("--prefix", help="measure one shard, e.g. A")
    ap.add_argument("--all", action="store_true", help="measure the whole corpus")
    ap.add_argument("--rea-only", action="store_true",
                    help="measure REA distributions absent from fez into --output-dir")
    ap.add_argument("--output-dir", help="record directory for --rea-only runs")
    ap.add_argument("--status", help="only distributions whose current record has this status")
    ap.add_argument("--stale", action="store_true",
                    help="only records measured at another mutsu commit or rakudo version")
    ap.add_argument("--rollup", action="store_true",
                    help="regenerate summary.json / summary.md / history.svg and exit")
    ap.add_argument("--regrade", action="store_true",
                    help="re-apply ecosystem/accepted-divergences.toml to the stored "
                         "records, then --rollup; measures nothing")
    ap.add_argument("--history", action="store_true",
                    help="with --rollup, also append a history.tsv row (full sweeps only)")
    ap.add_argument("--previous-ref", metavar="REF",
                    help="with --rollup, the ledger commit summary.md's regression "
                         "list compares against (default: ecosystem/.ledger-ref)")
    ap.add_argument("--jobs", type=int, default=1)
    ap.add_argument("--timeout", type=int, default=120, help="per test file, both sides")
    ap.add_argument("--attempts", type=int, default=3, help="retries for a non-passing file")
    ap.add_argument("--max-files", type=int, default=0, help="cap files per distribution")
    ap.add_argument("--include-xt", action="store_true")
    ap.add_argument("--sandbox", choices=["bwrap", "none"], default="bwrap")
    ap.add_argument("--refresh-index", action="store_true")
    ap.add_argument("--no-index-snapshot", action="store_true",
                    help="do not rewrite ecosystem/index-snapshot.json "
                         "(already implied by --only: corpus-level provenance "
                         "must not be dated by a targeted re-measure)")
    ap.add_argument("--dry-run", action="store_true", help="resolve and print the plan only")
    args = ap.parse_args()

    if args.rea_only and not args.output_dir:
        ap.error("--rea-only requires --output-dir")
    if not args.rea_only:
        eco.require_ledger(DISTS_DIR)
    if args.regrade:
        regrade()
    if args.rollup or args.regrade:
        summary = rollup(append_history=args.history, previous_ref=args.previous_ref)
        print(json.dumps(summary, indent=2, sort_keys=True))
        return 0
    if not (args.only or args.prefix or args.all or args.status or args.stale):
        ap.error("nothing selected: pass --only / --prefix / --all / --status / --stale")

    args = preflight(args)
    args.file_overrides = eco.load_file_overrides(OVERRIDE_LIST)
    index = eco.load_index(refresh=args.refresh_index)
    global _active_args
    _active_args = args
    if args.rea_only:
        index.targets = index.rea_targets
        if not (args.only or args.prefix or args.all):
            args.all = True
        args.no_index_snapshot = True
    os.makedirs(DATA_DIR, exist_ok=True)
    write_index_snapshot(index, args)

    bundled = bundled_modules()
    names = select(index, args)
    log(f"sandbox: {'bwrap' if args.sandbox else 'NONE'} | mutsu {args.mutsu_commit} | "
        f"rakudo {args.raku_version} | {len(names)} distribution(s)")
    if args.dry_run:
        for n in names:
            resolved, unresolved = index.closure(n)
            log(f"{n:40} deps={len(resolved)} unresolved={unresolved or '-'}")
        return 0

    done = collections.Counter()

    def work(name):
        try:
            record = sweep_dist(name, index, args, bundled)
        except Exception as exc:  # noqa: BLE001 - see below
            # One distribution must never cost the shard. A `Cro::*` tarball
            # containing an absolute symlink raised tarfile.AbsoluteLinkError out
            # of the extractor, through `pool.map`, and killed the whole sweep
            # process at distribution 93 of 124 -- the 32 after it were never
            # measured, and only the `if: always()` staging in the workflow saved
            # the 92 before it. A malformed tarball, an unreadable META6.json or a
            # surprise from any of 1624 unaudited archives is a fact about that
            # distribution, so it is recorded as one.
            record = harness_error_record(name, index, args, exc)
        if args.rea_only:
            os.makedirs(args.output_dir, exist_ok=True)
            path = os.path.join(args.output_dir, shard_of(name), eco.record_filename(name))
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w", encoding="utf-8") as fh:
                json.dump(record, fh, indent=2, sort_keys=True, ensure_ascii=False)
                fh.write("\n")
            changed = True
        else:
            changed = write_record(record)
        with _tally_lock:
            done[record["status"]] += 1
            seen = sum(done.values())
        t = record["totals"]
        log(f"[{seen}/{len(names)}] {name:40} {record['status']:12} "
            f"{t['parity_files']}/{t['baseline_files']} files"
            f"{'' if changed else '  (unchanged)'}")

    if args.jobs > 1:
        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
            list(pool.map(work, names))
    else:
        for name in names:
            work(name)

    log("\n=== sweep complete ===")
    for status, count in sorted(done.items()):
        log(f"  {status:14} {count}")
    log("\nrun `--rollup` to regenerate summary.json / summary.md"
        + (" / history.tsv" if args.all else ""))
    return 0


def harness_error_record(name, index, opts, exc) -> dict:
    """A record for a distribution the harness itself could not process.

    `skipped` rather than a failure verdict: nothing was measured, so charging it
    to mutsu would be a lie, and `blocked_dep` already means something specific.
    The exception is written into `note` so the ledger says why instead of the
    distribution simply being absent.
    """
    return {
        "schema": SCHEMA, "dist": name,
        **({"dataset": "rea-only-v1"} if opts.rea_only else {}),
        "version": (index.dists.get(name, {}).get("version") or "?"),
        "source": {"index": source_index(index, name), "url": index.url(name)},
        "measured": {
            "date": dt.date.today().isoformat(),
            "mutsu_commit": opts.mutsu_commit, "mutsu_version": opts.mutsu_version,
            "raku_version": opts.raku_version, "raku_backend": opts.raku_backend,
            "host": opts.host, "sandbox": "bwrap" if opts.sandbox else "none",
            "attempts": opts.attempts, "harness": HARNESS,
        },
        "status": "skipped",
        "note": f"harness error: {type(exc).__name__}: {exc}",
        "files": [],
        "totals": empty_totals(),
    }


def bundled_modules() -> set[str]:
    """Distribution and module names mutsu bundles under modules/."""
    names = set()
    modules_dir = os.path.join(REPO, "modules")
    for entry in sorted(os.listdir(modules_dir)) if os.path.isdir(modules_dir) else []:
        meta = eco.read_meta6(os.path.join(modules_dir, entry))
        if not meta:
            continue
        if meta.get("name"):
            names.add(meta["name"])
        names.update(meta.get("provides") or {})
    return names


# --- self-test ---------------------------------------------------------------

def _self_test() -> int:
    """`python3 scripts/ecosystem-sweep.py --self-test`

    Covers measure()'s retry budget, the one piece of this harness whose bugs
    are invisible in the records it writes: a file wrongly called `timeout` just
    disappears from the KPI, which looks exactly like a distribution that has
    no baseline.
    """
    global run
    real_run = run
    failures = []

    def check(name, cond):
        print(f"{'ok' if cond else 'NOT OK'} - {name}")
        if not cond:
            failures.append(name)

    def scripted(*plan):
        """Stub `run` from a list of (budget_needed, output) pairs: the attempt
        times out unless the budget it was given covers budget_needed."""
        calls = []

        def fake(cmd, cwd, timeout, sandbox, sbx_home, writable=(),
                 cache_dir=None):
            needed, out = plan[min(len(calls), len(plan) - 1)]
            calls.append(timeout)
            if needed > timeout:
                return None, "SWEEP-TIMEOUT"
            return 0, out
        return fake, calls

    passing = "ok 1 - fine\n1..1\n"
    dying = "Died horribly\n"

    # A file that needs a little more than the budget -- DateTime::React's
    # t/01-basic.t -- must end up `pass`, and must NOT be called flaky: it is
    # slow, not non-deterministic.
    run, calls = scripted((130, passing))
    side, flaky = measure(["x"], ".", 120, None, None, (), 3)
    check("slow file passes on the escalated retry", side["verdict"] == "pass")
    check("slow file is not flaky", flaky is False)
    check("escalated retry doubled the budget", calls == [120, 240])

    # A genuine hang is still a timeout, and costs one escalated retry rather
    # than two same-budget ones.
    run, calls = scripted((10**9, passing))
    side, flaky = measure(["x"], ".", 120, None, None, (), 3)
    check("a hang is still a timeout", side["verdict"] == "timeout")
    check("a hang stops after the escalated retry", calls == [120, 240])

    # A pass first time costs exactly one run, and retries are still spent on
    # genuinely flaky non-timeout verdicts.
    run, calls = scripted((0, passing))
    side, flaky = measure(["x"], ".", 120, None, None, (), 3)
    check("a passing file runs once", calls == [120] and side["verdict"] == "pass")

    run, calls = scripted((0, dying), (0, passing))
    side, flaky = measure(["x"], ".", 120, None, None, (), 3)
    check("a die still retries at the same budget", calls == [120, 120])
    check("die-then-pass is flaky", flaky is True and side["verdict"] == "pass")

    # A timeout followed by a real failure reports the failure: the timeout was
    # only ever a statement about the budget.
    run, calls = scripted((130, dying))
    side, flaky = measure(["x"], ".", 120, None, None, (), 3)
    check("a later verdict replaces a budget-limited timeout", side["verdict"] == "die")

    # With no retry budget at all, nothing is escalated.
    run, calls = scripted((130, passing))
    side, flaky = measure(["x"], ".", 120, None, None, (), 1)
    check("attempts=1 does not escalate", calls == [120] and side["verdict"] == "timeout")

    # A module reachable only through META6 provides must become visible to
    # both interpreters without changing either extracted distribution.
    with tempfile.TemporaryDirectory() as tmp:
        dist = os.path.join(tmp, "dist")
        dep = os.path.join(tmp, "dep")
        for root, name, module in ((dist, "Main", "Main::Module"),
                                   (dep, "Dependency", "Dep::Module")):
            source = os.path.join(root, "lib", name, "Nested", "Module.rakumod")
            os.makedirs(os.path.dirname(source))
            with open(source, "w", encoding="utf-8") as fh:
                fh.write(f"unit module {module};\n")
            with open(os.path.join(root, "META6.json"), "w", encoding="utf-8") as fh:
                json.dump({"provides": {module: f"lib/{name}/Nested/Module.rakumod"}}, fh)
        libs = include_paths([dist, dep], tmp)
        check("provides overlays stay beside their distribution's lib path",
              libs == ["-I", os.path.join(tmp, "provides", "0"),
                       "-I", os.path.join(dist, "lib"),
                       "-I", os.path.join(tmp, "provides", "1"),
                       "-I", os.path.join(dep, "lib")])
        check("nonstandard main and dependency modules resolve through links",
              all(os.path.islink(os.path.join(libs[pos], *module.split("::"))
                                 + ".rakumod")
                  for pos, module in ((1, "Main::Module"), (5, "Dep::Module"))))
        check("the extracted modules remain ordinary files",
              all(not os.path.islink(os.path.join(root, "lib", name, "Nested",
                                                  "Module.rakumod"))
                  for root, name in ((dist, "Main"), (dep, "Dependency"))))
        standard = os.path.join(tmp, "standard")
        os.makedirs(os.path.join(standard, "lib"))
        with open(os.path.join(standard, "lib", "Normal.rakumod"), "w",
                  encoding="utf-8") as fh:
            fh.write("unit module Normal;\n")
        with open(os.path.join(standard, "META6.json"), "w", encoding="utf-8") as fh:
            json.dump({"provides": {"Normal": "lib/Normal.rakumod"}}, fh)
        check("a standard provides path needs no overlay",
              include_paths([standard], os.path.join(tmp, "standard-run"))
              == ["-I", os.path.join(standard, "lib")])
        raku_source = os.path.join(standard, "lib", "Other.raku")
        with open(raku_source, "w", encoding="utf-8") as fh:
            fh.write("unit module Other;\n")
        with open(os.path.join(standard, "META6.json"), "w", encoding="utf-8") as fh:
            json.dump({"provides": {"Other": "lib/Other.raku"}}, fh)
        raku_libs = include_paths([standard], os.path.join(tmp, "raku-run"))
        check("a .raku source receives a loader-visible .rakumod link",
              os.path.realpath(os.path.join(raku_libs[1], "Other.rakumod"))
              == raku_source)
        with open(os.path.join(dist, "META6.json"), "w", encoding="utf-8") as fh:
            json.dump({"provides": {"Escape": "../outside.rakumod"}}, fh)
        try:
            include_paths([dist], os.path.join(tmp, "unsafe"))
            refused = False
        except ValueError:
            refused = True
        check("a provides path outside its extracted distribution is refused", refused)
        outside = os.path.join(tmp, "outside.rakumod")
        with open(outside, "w", encoding="utf-8") as fh:
            fh.write("unit module Escape;\n")
        link = os.path.join(dist, "lib", "escape.rakumod")
        os.symlink(outside, link)
        with open(os.path.join(dist, "META6.json"), "w", encoding="utf-8") as fh:
            json.dump({"provides": {"Escape": "lib/escape.rakumod"}}, fh)
        try:
            include_paths([dist], os.path.join(tmp, "unsafe-link"))
            refused = False
        except ValueError:
            refused = True
        check("a provides symlink outside the distribution is refused", refused)

    # select(): a bulk selection subtracts ecosystem/exclude.txt, but --only
    # still measures a listed distribution on request -- an exclusion narrows
    # the automatic draw, it does not forbid a deliberate re-check.
    global EXCLUDE_LIST
    real_exclude_list = EXCLUDE_LIST
    with tempfile.TemporaryDirectory() as tmp:
        EXCLUDE_LIST = os.path.join(tmp, "exclude.txt")
        with open(EXCLUDE_LIST, "w", encoding="utf-8") as fh:
            fh.write("Excluded::Dist reason\n"
                     "Pinned::Old@1.0 reason\n"
                     "Pinned::New@1.0 reason\n")
        targets = {"Good::Dist": {}, "Excluded::Dist": {},
                   "Pinned::Old": {"version": "1.0"},
                   "Pinned::New": {"version": "1.1"}}
        index = eco.Index(targets, {**targets, "Legacy::Dist": {}}, {}, {})
        base_args = dict(only=[], prefix=None, status=None, stale=False)
        got = select(index, argparse.Namespace(**base_args))
        check("a bulk selection drops the excluded distribution and the pinned release, "
              "but measures a newer release of a pinned one",
              got == ["Good::Dist", "Pinned::New"])
        got = select(index, argparse.Namespace(**{**base_args, "only": ["Excluded::Dist"]}))
        check("--only still measures an excluded distribution",
              got == ["Excluded::Dist"])
        got = select(index, argparse.Namespace(**{**base_args, "only": ["Legacy::Dist"]}))
        check("--only measures a named REA-only distribution",
              got == ["Legacy::Dist"] and source_index(index, "Legacy::Dist") == "rea")
        index.targets = {"Legacy::Dist": {}, "Other::Legacy": {}}
        rea_only_args = argparse.Namespace(**{**base_args, "only": ["Legacy::Dist"],
                                                "all": False})
        check("REA-only --only selection does not expand to the full target set",
              select(index, rea_only_args) == ["Legacy::Dist"])
        check("a REA-only target's record still names the REA index as its source",
              source_index(index, "Legacy::Dist") == "rea"
              and source_index(index, "Good::Dist") == "fez")
    EXCLUDE_LIST = real_exclude_list

    # grade_file(): only a partial/regression file in exactly an accepted
    # shape becomes `accepted`, and totals_of() leaves it out of the KPI.
    passing_side = {"verdict": "pass", "ok": 7, "nok": 0, "plan": 7}
    failing_side = {"verdict": "fail", "ok": 6, "nok": 1, "plan": 7,
                    "first_failure": "not ok 6 -"}
    accepted = {("A::B", "t/x.t"): {"shape": {"verdict": "fail", "nok": 1,
                                              "first_failure": "not ok 6 -"}}}

    def graded(path, mutsu, **extra):
        return grade_file("A::B", {"path": path, "raku": passing_side,
                                   "mutsu": mutsu, **extra}, accepted)
    check("an accepted shape grades `accepted`", graded("t/x.t", failing_side) == "accepted")
    check("another failure in that file stays `partial`",
          graded("t/x.t", {**failing_side, "first_failure": "not ok 2 -"}) == "partial")
    check("a die in that file stays `regression`",
          graded("t/x.t", {**failing_side, "verdict": "die"}) == "regression")
    check("a pass in that file is `parity`", graded("t/x.t", passing_side) == "parity")
    check("a flaky file stays `no_baseline`",
          graded("t/x.t", failing_side, flaky=True) == "no_baseline")
    check("another file is not accepted", graded("t/y.t", failing_side) == "partial")
    totals = totals_of([
        {"cmp": "accepted", "raku": passing_side, "mutsu": failing_side},
        {"cmp": "parity", "raku": passing_side, "mutsu": passing_side}])
    check("an accepted file is out of the denominator",
          totals["baseline_files"] == 1 and status_of(totals) == "green")

    # file-overrides.txt: a listed file gets a longer budget (never a shorter
    # one) and/or the runner to itself; anything malformed is refused.
    with tempfile.TemporaryDirectory() as tmp:
        path = os.path.join(tmp, "file-overrides.txt")
        with open(path, "w", encoding="utf-8") as fh:
            fh.write("# header\n"
                     "A::B t/slow.t timeout=480 -- slow, #1\n"
                     "A::B t/timing.t alone -- timing assertion, #2\n"
                     "C t/x.t timeout=60 alone -- both, #3\n")
        table = eco.load_file_overrides(path)
        slow = table[("A::B", "t/slow.t")]
        check("timeout= raises the budget", slow.budget(120) == 480 and not slow.alone)
        check("an override never shortens the budget", table[("C", "t/x.t")].budget(120) == 120)
        check("alone is recorded", table[("A::B", "t/timing.t")].as_record() == {"alone": True})
        check("an unlisted file has no override", ("A::B", "t/other.t") not in table)
        for bad in ("A t/x.t timeout=480\n", "A t/x.t -- no option\n",
                    "A t/x.t timeout=abc -- r\n", "A t/x.t fast -- r\n",
                    "A t/x.t alone -- r\nA t/x.t alone -- r\n"):
            with open(path, "w", encoding="utf-8") as fh:
                fh.write(bad)
            try:
                eco.load_file_overrides(path)
                refused = False
            except SystemExit:
                refused = True
            check(f"a malformed override is refused: {bad.strip()!r}", refused)

    # RunGate: an `alone` run overlaps no shared run, and shared runs overlap.
    gate = eco.RunGate()
    active = {"shared": 0, "alone": 0, "max_shared": 0, "overlap": False}
    state_lock = threading.Lock()

    def hold(kind, secs):
        with (gate.alone() if kind == "alone" else gate.shared()):
            with state_lock:
                active[kind] += 1
                active["max_shared"] = max(active["max_shared"], active["shared"])
                if active["alone"] and (active["shared"] or active["alone"] > 1):
                    active["overlap"] = True
            time.sleep(secs)
            with state_lock:
                active[kind] -= 1
    threads = [threading.Thread(target=hold, args=(k, 0.05))
               for k in ["shared"] * 4 + ["alone"] + ["shared"] * 4 + ["alone"]]
    for t in threads:
        t.start()
    for t in threads:
        t.join()
    check("an alone run never overlaps another run", not active["overlap"])
    check("shared runs still overlap", active["max_shared"] > 1)

    # status_rows(): an excluded record is counted on the excluded row only,
    # whatever its own status; an in-scope one by its status.
    rows = status_rows(
        [{"dist": "Red::Out", "version": "1", "status": "red"},
         {"dist": "Green::In", "version": "1", "status": "green"},
         {"dist": "Red::In", "version": "1", "status": "red"},
         {"dist": "Pinned", "version": "2", "status": "red"}],
        {"Red::Out": (None, "out of scope"), "Pinned": ("1", "only 1")})
    check("the status table counts an excluded record only on its own row",
          rows == [["green", 1], ["red", 2], [EXCLUDED_ROW, 1]])
    check("no excluded row when nothing is excluded",
          status_rows([{"dist": "A", "version": "1", "status": "green"}], {})
          == [["green", 1]])

    # regressed_md(): the summary.md section, with or without a base commit.
    md = regressed_md([("Grid", "1", "green", "red", ["t/a.t"]),
                       ("Wide", "2", "partial", "partial",
                        ["t/1.t", "t/2.t", "t/3.t", "t/4.t"])])
    check("a regression is listed with the file that lost parity",
          "- `Grid` 1: green → red (1 file lost parity: `t/a.t`)" in md)
    check("more than three lost files are elided",
          "- `Wide` 2: partial → partial (4 files lost parity: "
          "`t/1.t`, `t/2.t`, `t/3.t`, …)" in md)
    check("an empty list says so", regressed_md([])[-1] == "_None._")
    check("no base commit says so", "not available" in regressed_md(None)[-1])

    run = real_run
    print(f"ecosystem-sweep self-test: "
          f"{'all cases pass' if not failures else f'{len(failures)} FAILED'}")
    return 1 if failures else 0


if __name__ == "__main__":
    if "--self-test" in sys.argv:
        raise SystemExit(_self_test())
    raise SystemExit(main())
