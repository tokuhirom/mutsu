#!/usr/bin/env python3
"""Roll one REA-only sweep up into the `rea-data` ledger.

The REA-only sweep (.github/workflows/rea-ecosystem-sweep.yml, ADR-20342 and
its 2026-12-15 amendment) measures the distributions that are in the Raku
Ecosystem Archive but not in fez. Its records are a companion dataset, kept
apart from the canonical fez ledger on `ecosystem-data`: they live on their own
orphan branch, `rea-data`, under `rea/`:

    rea/dists/<shard>/<record>.json   the latest full run's records, replaced wholesale
    rea/summary.json                  KPI, the non-green list and the regressions
    rea/history.tsv                   one row per published run

    python3 scripts/rea-rollup.py --records RUN_OUTPUT_DIR --ledger LEDGER_CHECKOUT \
        [--run-url URL]

A regression is a distribution that is not green now and was green in some
earlier published run. `last_green` remembers when (date and mutsu commit) for
every distribution that was ever green, carried from summary to summary, so a
regression that lasts several days keeps pointing at the last good commit,
which is what a bisect starts from. `new` marks the ones that were still green
in the run just before this one.

The site's ecosystem page shows `summary.json` beside the fez KPI
(scripts/gen-ecosystem-manifest.py --rea).
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import os
import shutil
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ecosystem_common as eco  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
EXCLUDE_LIST = os.path.join(REPO, "ecosystem", "exclude.txt")

# Statuses that count against mutsu (the KPI's graded set minus green).
FAILING = ("red", "partial", "blocked_load", "blocked_dep")
STATUS_ORDER = ["red", "partial", "blocked_load", "blocked_dep", "skipped"]
HISTORY_HEADER = ("date\tgenerated_at\tmutsu_commit\traku_version\tgraded\tgreen"
                  "\tdist_parity\tfile_parity\tregressions\trun_url\n")


def first_reason(record: dict) -> str:
    """One line saying why this distribution is not green (the fez page's rule)."""
    status = record.get("status")
    if status == "blocked_dep":
        missing = record.get("deps", {}).get("unresolved") or []
        return "missing dependency: " + ", ".join(missing[:3]) if missing else ""
    if status == "blocked_load":
        for module, detail in (record.get("load") or {}).items():
            if detail not in ("ok", "raku_also_fails"):
                return f"{module}: {detail}"
        return ""
    if status == "skipped":
        return record.get("note") or ""
    for entry in record.get("files") or []:
        if entry.get("cmp") in ("regression", "partial"):
            return (entry.get("mutsu") or {}).get("first_failure") or ""
    return ""


def copy_records(source: str, dest: str) -> int:
    """Replace `dest` with the shard directories of a run's output.

    The run's output directory also holds the index snapshot (`index/`) and
    provenance text files; only the one-letter shard directories are records.
    """
    if os.path.isdir(dest):
        shutil.rmtree(dest)
    os.makedirs(dest)
    count = 0
    for entry in sorted(os.listdir(source)):
        path = os.path.join(source, entry)
        if not (os.path.isdir(path) and len(entry) == 1):
            continue
        shutil.copytree(path, os.path.join(dest, entry))
        count += sum(1 for n in os.listdir(path) if n.endswith(".json"))
    return count


def rollup(records: list[dict], previous: dict | None, exclude: dict,
           run_url: str = "", now: str | None = None) -> dict:
    """The summary for one run, given the previous published summary (or None)."""
    previous = previous or {}
    prev_status = previous.get("statuses") or {}
    last_green = dict(previous.get("last_green") or {})
    now = now or dt.datetime.now(dt.timezone.utc).replace(microsecond=0).isoformat()

    counted = [r for r in records
               if not eco.is_excluded(exclude, r.get("dist"), r.get("version"))]
    numbers = eco.kpi(records, exclude)

    # The provenance of the run: every record of one run shares it, but take
    # the newest in case a hand-assembled directory mixes runs.
    measured = {}
    for r in counted:
        m = r.get("measured") or {}
        if m.get("date", "") >= measured.get("date", ""):
            measured = m

    statuses, failing, regressions, fixed = {}, [], [], []
    by_status: dict[str, int] = {}
    for r in sorted(counted, key=lambda r: r["dist"].lower()):
        dist, status = r["dist"], r.get("status", "skipped")
        statuses[dist] = status
        by_status[status] = by_status.get(status, 0) + 1
        m = r.get("measured") or {}
        if status == "green":
            last_green[dist] = {"date": m.get("date"), "mutsu_commit": m.get("mutsu_commit")}
            if dist in prev_status and prev_status[dist] != "green":
                fixed.append(dist)
            continue
        totals = r.get("totals") or {}
        row = {
            "dist": dist,
            "version": r.get("version", "?"),
            "status": status,
            "passed": totals.get("parity_files", 0),
            "baseline": totals.get("baseline_files", 0),
            "reason": first_reason(r)[:160],
        }
        if status in FAILING:
            failing.append(row)
        # `skipped` (harness error) after a green run is a regression too: the
        # distribution stopped being measurable, which needs a look either way.
        # `no_baseline` is rakudo's failure, never mutsu's.
        if dist in last_green and status != "no_baseline":
            regressions.append({**row,
                                "last_green": last_green[dist],
                                "new": prev_status.get(dist) == "green"})

    def order(row):
        s = row["status"]
        return (STATUS_ORDER.index(s) if s in STATUS_ORDER else 99, row["dist"].lower())

    failing.sort(key=order)
    regressions.sort(key=lambda row: (not row["new"], *order(row)))
    # A distribution that left the REA-only set (it reached fez, or REA dropped
    # it) is no longer measured here; forget it rather than report it forever.
    last_green = {d: v for d, v in last_green.items() if d in statuses}

    return {
        "dataset": "rea-only-v1",
        "generated_at": now,
        "run_url": run_url,
        "measured": {k: measured.get(k) for k in
                     ("date", "mutsu_commit", "mutsu_version", "raku_version", "host")},
        "previous": {"generated_at": previous.get("generated_at"),
                     "mutsu_commit": (previous.get("measured") or {}).get("mutsu_commit")}
        if previous else None,
        "distributions": len(counted),
        "by_status": dict(sorted(by_status.items())),
        "dist_parity": numbers["dist_parity"],
        "file_parity": numbers["file_parity"],
        "graded": numbers["graded_distributions"],
        "green": numbers["green_distributions"],
        "failing": failing,
        "regressions": regressions,
        "fixed": fixed,
        "statuses": statuses,
        "last_green": dict(sorted(last_green.items())),
    }


def history_row(summary: dict) -> str:
    m = summary["measured"]
    cells = [m.get("date") or "", summary["generated_at"], m.get("mutsu_commit") or "",
             m.get("raku_version") or "", summary["graded"], summary["green"],
             summary["dist_parity"], summary["file_parity"],
             len(summary["regressions"]), summary["run_url"]]
    return "\t".join(str(c) for c in cells) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--records", help="the sweep's --output-dir (shard dirs of records)")
    ap.add_argument("--ledger", help="a checkout of the rea-data branch (may be empty)")
    ap.add_argument("--run-url", default="")
    ap.add_argument("--self-test", action="store_true")
    args = ap.parse_args()
    if args.self_test:
        return _self_test()
    if not (args.records and args.ledger):
        ap.error("--records and --ledger are required")

    root = os.path.join(args.ledger, "rea")
    summary_path = os.path.join(root, "summary.json")
    previous = None
    if os.path.exists(summary_path):
        with open(summary_path, encoding="utf-8") as fh:
            previous = json.load(fh)

    count = copy_records(args.records, os.path.join(root, "dists"))
    if count == 0:
        sys.exit(f"no records under {args.records}; refusing to publish an empty run")
    records = eco.load_records(os.path.join(root, "dists"))
    summary = rollup(records, previous, eco.load_exclude(EXCLUDE_LIST), args.run_url)

    with open(summary_path, "w", encoding="utf-8") as fh:
        json.dump(summary, fh, indent=1, sort_keys=True, ensure_ascii=False)
        fh.write("\n")
    history = os.path.join(root, "history.tsv")
    fresh = not os.path.exists(history)
    with open(history, "a", encoding="utf-8") as fh:
        if fresh:
            fh.write(HISTORY_HEADER)
        fh.write(history_row(summary))

    print(f"REA-only: {summary['green']}/{summary['graded']} green "
          f"({summary['dist_parity']}%), {len(summary['failing'])} failing, "
          f"{len(summary['regressions'])} regression(s) "
          f"({sum(r['new'] for r in summary['regressions'])} new), "
          f"{len(summary['fixed'])} fixed")
    for r in summary["regressions"]:
        lg = r["last_green"]
        print(f"  {'NEW ' if r['new'] else '    '}{r['dist']:40} {r['status']:12} "
              f"last green {lg.get('date')} @ {lg.get('mutsu_commit')}")
    return 0


def _self_test() -> int:
    def rec(dist, status, commit, date, baseline=2, passed=None):
        return {"dist": dist, "version": "1", "status": status,
                "measured": {"date": date, "mutsu_commit": commit},
                "totals": {"baseline_files": baseline,
                           "parity_files": baseline if passed is None else passed}}

    day1 = [rec("A", "green", "c1", "2026-12-15"), rec("B", "green", "c1", "2026-12-15"),
            rec("C", "partial", "c1", "2026-12-15", passed=1),
            rec("N", "no_baseline", "c1", "2026-12-15", baseline=0)]
    s1 = rollup(day1, None, {}, now="2026-12-15T15:00:00+00:00")
    assert s1["green"] == 2 and s1["graded"] == 3, s1
    assert s1["regressions"] == [] and s1["fixed"] == [], s1
    assert [r["dist"] for r in s1["failing"]] == ["C"], s1["failing"]

    day2 = [rec("A", "red", "c2", "2026-12-16", passed=0), rec("B", "green", "c2", "2026-12-16"),
            rec("C", "green", "c2", "2026-12-16"), rec("N", "no_baseline", "c2", "2026-12-16", 0)]
    s2 = rollup(day2, json.loads(json.dumps(s1)), {}, now="2026-12-16T15:00:00+00:00")
    assert [(r["dist"], r["new"], r["last_green"]["mutsu_commit"]) for r in s2["regressions"]] \
        == [("A", True, "c1")], s2["regressions"]
    assert s2["fixed"] == ["C"], s2["fixed"]

    # Still broken the next day: still a regression, no longer new, same last-good commit.
    day3 = [dict(r, measured={"date": "2026-12-17", "mutsu_commit": "c3"}) for r in day2]
    s3 = rollup(day3, json.loads(json.dumps(s2)), {}, now="2026-12-17T15:00:00+00:00")
    assert [(r["dist"], r["new"], r["last_green"]["mutsu_commit"]) for r in s3["regressions"]] \
        == [("A", False, "c1")], s3["regressions"]

    # An excluded distribution is out of everything, like in the fez KPI.
    s4 = rollup(day3, json.loads(json.dumps(s3)), {"A": (None, "out of scope")})
    assert s4["regressions"] == [] and "A" not in s4["statuses"], s4
    assert "\t" in history_row(s4)
    print("rea-rollup self-test: ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
