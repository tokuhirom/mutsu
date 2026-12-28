#!/usr/bin/env python3
"""How busy the CI runners are (ADR-23780 D6).

Reads the last runs of the `CI` workflow with `gh api` and prints, per hour, how
long jobs waited for a runner and how many ran at once; then the runner minutes
per run and the share spent on runs that were cancelled. The suites run in three
jobs next to each other, which only helps while runners are free: the first table
says whether they are.

Usage: scripts/ci-load.py [--runs N]     (default 100; one API call per run)
       scripts/ci-load.py --self-test

Only `gh` with read access to the repository is needed. Times are UTC.
"""

import argparse
import collections
import json
import statistics
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta, timezone

REPO = "tokuhirom/mutsu"


def api(path):
    done = subprocess.run(["gh", "api", path], capture_output=True, text=True)
    if done.returncode != 0:
        sys.exit(f"ci-load: gh api {path}: {done.stderr.strip()}")
    return json.loads(done.stdout)


def when(text):
    return datetime.fromisoformat(text.replace("Z", "+00:00"))


def on_a_runner(job):
    """Skipped jobs, and jobs cancelled while they waited, never had a runner."""
    return bool(job.get("runner_id") and job.get("started_at")) and job["conclusion"] != "skipped"


def span(job, now):
    end = when(job["completed_at"]) if job.get("completed_at") else now
    return when(job["started_at"]), end


def minutes(jobs, now):
    return sum((end - start).total_seconds() for start, end in (span(j, now) for j in jobs)) / 60


def running_at(jobs, now, hour):
    """The mean and the largest number of jobs running in one hour, sampled each minute."""
    spans = [span(j, now) for j in jobs]
    samples = [
        sum(start <= at < end for start, end in spans)
        for at in (hour + timedelta(minutes=m) for m in range(60))
        if at <= now
    ]
    return statistics.mean(samples), max(samples)


def percentile(values, share):
    ordered = sorted(values)
    return ordered[min(len(ordered) - 1, int(share * len(ordered)))]


def report(runs, now):
    """`runs` is a list of (run, its jobs)."""
    lines = []
    jobs = [j for _, js in runs for j in js if on_a_runner(j)]
    waits = collections.defaultdict(list)
    for job in jobs:
        created = when(job["created_at"])
        hour = created.replace(minute=0, second=0, microsecond=0)
        waits[hour].append(max(0.0, (when(job["started_at"]) - created).total_seconds() / 60))
    lines.append("hour (UTC)        jobs  wait: median  p90   max   running: mean  max")
    for hour in sorted(waits):
        w = waits[hour]
        mean, most = running_at(jobs, now, hour)
        lines.append(
            f"{hour:%Y-%m-%d %H:00}  {len(w):4}  {statistics.median(w):12.1f} {percentile(w, 0.9):5.1f}"
            f" {max(w):5.1f}  {mean:14.1f} {most:4}"
        )

    waiting = sum(j["status"] in ("queued", "waiting", "pending") for _, js in runs for j in js)
    lines.append(f"\njobs waiting for a runner now: {waiting}")

    by_result = collections.defaultdict(list)
    for run, js in runs:
        used = minutes([j for j in js if on_a_runner(j)], now)
        by_result[run["conclusion"] or run["status"]].append(used)
    total = sum(map(sum, by_result.values())) or 1
    lines.append("\nresult        runs  runner minutes: total  median per run  share")
    for result, used in sorted(by_result.items(), key=lambda kv: -sum(kv[1])):
        lines.append(
            f"{result:12} {len(used):5}  {sum(used):21.0f}  {statistics.median(used):14.1f}"
            f"  {100 * sum(used) / total:4.0f}%"
        )
    return "\n".join(lines)


def self_test():
    now = datetime(2026, 1, 1, 2, 0, tzinfo=timezone.utc)

    def job(created, started, completed, conclusion="success", runner=1):
        at = lambda t: t and f"2026-01-01T{t}:00Z"
        return {
            "created_at": at(created),
            "started_at": at(started),
            "completed_at": at(completed),
            "conclusion": conclusion,
            "status": "completed" if completed else "in_progress",
            "runner_id": runner,
        }

    runs = [
        ({"conclusion": "success", "status": "completed"}, [job("00:00", "00:10", "00:40")]),
        (
            {"conclusion": "cancelled", "status": "completed"},
            [job("00:00", "00:00", "00:10"), job("00:00", "00:05", "00:05", "skipped", 0)],
        ),
        ({"conclusion": None, "status": "in_progress"}, [job("01:00", "01:00", None, None)]),
    ]
    text = report(runs, now)
    expected = [
        "2026-01-01 00:00     2           5.0  10.0  10.0             0.7    1",
        "2026-01-01 01:00     1           0.0   0.0   0.0             1.0    1",
        "jobs waiting for a runner now: 0",
        "success          1                     30            30.0    30%",
        "cancelled        1                     10            10.0    10%",
        "in_progress      1                     60            60.0    60%",
    ]
    missing = [line for line in expected if line not in text.splitlines()]
    if missing:
        sys.exit("ci-load self-test: missing\n" + "\n".join(missing) + "\nin\n" + text)
    print("ci-load self-test: ok")


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--runs", type=int, default=100)
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        return self_test()
    runs = []
    page = 1
    while len(runs) < args.runs:
        got = api(f"repos/{REPO}/actions/workflows/ci.yml/runs?per_page=100&page={page}")["workflow_runs"]
        if not got:
            break
        runs += got
        page += 1
    runs = runs[: args.runs]
    with ThreadPoolExecutor(8) as pool:
        jobs = pool.map(
            lambda run: api(f"repos/{REPO}/actions/runs/{run['id']}/jobs?per_page=100")["jobs"], runs
        )
        print(report(list(zip(runs, jobs)), datetime.now(timezone.utc)))


if __name__ == "__main__":
    main()
