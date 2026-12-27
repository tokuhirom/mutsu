#!/usr/bin/env python3
"""The numbers of a CI review (docs/ci-strategy.md, "How to review").

Reads every run of the `CI` workflow created on the given UTC days with `gh api`
and prints:

  1. runs by result, and the runner minutes and median time of each job
  2. the median and 90th percentile of the long steps, on green pull requests
  3. which step failed on pull requests, and how often nothing else failed
  4. the test files that failed: in the pull request's own diff or not
  5. test files that failed on three or more branches: with all their failures
     inside an hour or two this is `main` being broken, not the pull requests
  6. every run on `main`

Usage: scripts/ci-review.py 2026-12-25 2026-12-27     (first and last day)
       scripts/ci-review.py --self-test

One API call per run, one log per failed suite and one or two calls per branch
with a failed suite: three days in December 2026 were 1,089 runs. Answers are
cached under tmp/ci-review/. How long jobs waited for a runner is
scripts/ci-load.py's subject.
"""

import argparse
import collections
import json
import os
import re
import statistics
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from datetime import date, datetime, timedelta

REPO = "tokuhirom/mutsu"
CACHE = "tmp/ci-review"
SUITES = ("TAP tests", "Roast tests", "RakuAST EVAL")
# The job that builds the release binary; `test-suites` did until 2026-12-27.
BUILDS = ("build-release", "test-suites")
# prove's summary also lists files that only passed a TODO: exit 0, Failed: 0.
SUMMARY = re.compile(r"(\S+\.(?:t|rakutest))\s+\(Wstat: (\d+)[^)]*?(?:Failed: (\d+))?\)")


def api(path, name=None, text=False):
    """GET, cached in tmp/ci-review/<name>. None when the API refuses (an expired log)."""
    cached = name and os.path.join(CACHE, name)
    if cached and os.path.exists(cached):
        with open(cached, encoding="utf-8") as f:
            body = f.read()
    else:
        done = subprocess.run(["gh", "api", path], capture_output=True)
        if done.returncode != 0:
            print(f"ci-review: gh api {path}: {done.stderr.decode().strip()}", file=sys.stderr)
            return None
        body = done.stdout.decode("utf-8", "replace")
        if cached:
            with open(cached, "w", encoding="utf-8") as f:
                f.write(body)
    return body if text else json.loads(body)


def when(text):
    return datetime.fromisoformat(text.replace("Z", "+00:00"))


def minutes(item):
    if not (item.get("started_at") and item.get("completed_at")):
        return 0.0
    return max(0.0, (when(item["completed_at"]) - when(item["started_at"])).total_seconds() / 60)


def ran(job):
    return job["conclusion"] not in (None, "skipped") and job.get("started_at")


def p90(values):
    return sorted(values)[min(len(values) - 1, int(0.9 * len(values)))]


def failed_steps(jobs):
    """(job, step) pairs that failed. The aggregator `test` only repeats other jobs, unless its
    own check of the merged tree failed."""
    return {
        (j["name"], s["name"])
        for j in jobs
        for s in j.get("steps") or []
        if s["conclusion"] == "failure" and s["name"] != "Every half succeeded"
    }


def failed_files(log):
    return sorted({f for f, status, failed in SUMMARY.findall(log) if status != "0" or failed not in ("", "0")})


def time_table(runs):
    lines = ["result      " + "  ".join(f"{k}: {v}" for k, v in
             collections.Counter(str(r["conclusion"]) for r, _ in runs).most_common())]
    by_job = collections.defaultdict(list)
    by_step = collections.defaultdict(list)
    for run, jobs in runs:
        for job in filter(ran, jobs):
            by_job[job["name"]].append((minutes(job), job["conclusion"]))
            if job["conclusion"] == "success":
                for step in job.get("steps") or []:
                    if step["conclusion"] == "success":
                        by_step[job["name"], step["name"]].append(minutes(step))
    whole = [
        (max(when(j["completed_at"]) for j in jobs if j.get("completed_at")) - when(run["created_at"])).total_seconds() / 60
        for run, jobs in runs
        if run["conclusion"] == "success" and run.get("run_attempt") == 1
        and any(j["name"] in BUILDS and j["conclusion"] == "success" for j in jobs)
    ]
    if whole:
        lines.append(f"green run that builds, first attempt, creation to last job ({len(whole)} runs): "
                     f"median {statistics.median(whole):.1f}, p90 {p90(whole):.1f} minutes")
    total = sum(m for js in by_job.values() for m, _ in js) or 1
    lines.append(f"runner minutes: {total:.0f}")
    lines.append("\njob                 runs  share  green: median  p90 (minutes)")
    for name, js in sorted(by_job.items(), key=lambda kv: -sum(m for m, _ in kv[1])):
        green = [m for m, c in js if c == "success"] or [0]
        lines.append(f"{name:18} {len(js):5}  {100 * sum(m for m, _ in js) / total:4.0f}%"
                     f"  {statistics.median(green):13.1f} {p90(green):5.1f}")
    lines.append("\nstep of 1 minute or more                             median   p90")
    for (job, step), ms in sorted(by_step.items(), key=lambda kv: -statistics.median(kv[1])):
        if statistics.median(ms) >= 1:
            lines.append(f"{job + ': ' + step:52.52} {statistics.median(ms):6.1f} {p90(ms):5.1f}")
    return lines


def failure_table(runs):
    total, alone = collections.Counter(), collections.Counter()
    for _, jobs in runs:
        steps = failed_steps(jobs)
        total.update(steps)
        if len(steps) == 1:
            alone.update(steps)
    lines = ["failed  alone  step"]
    lines += [f"{n:6} {alone[s]:6}  {s[0]}: {s[1]}" for s, n in total.most_common()]
    return lines


def file_tables(failures):
    """`failures`: dicts with step, branch, created, bad (files) and diff (the PR's files)."""
    lines = ["suite                 runs  only files of the diff  some  only other files"]
    for suite in SUITES:
        of = [f for f in failures if f["step"].startswith(suite) and f["bad"]]
        own = sum(set(f["bad"]) <= set(f["diff"]) for f in of)
        none = sum(not set(f["bad"]) & set(f["diff"]) for f in of)
        lines.append(f"{suite:20} {len(of):5}  {own:22}  {len(of) - own - none:4}  {none:16}")
    seen = collections.defaultdict(list)
    for f in failures:
        for bad in f["bad"]:
            seen[bad].append(f)
    lines.append("\nfailed on 3 or more branches (runs, first, last)")
    for bad, of in sorted(seen.items(), key=lambda kv: -len(kv[1])):
        if len({f["branch"] for f in of}) >= 3:
            at = sorted(f["created"] for f in of)
            lines.append(f"{len(of):4}  {at[0][:16]}  {at[-1][:16]}  {bad}")
    return lines


def diff_of(branch):
    prs = api(f"repos/{REPO}/pulls?state=all&head={REPO.split('/')[0]}:{branch}", f"pulls-{branch.replace('/', '_')}")
    files = set()
    for pr in (prs or [])[:2]:
        got = api(f"repos/{REPO}/pulls/{pr['number']}/files?per_page=100", f"files-{pr['number']}")
        files |= {f["filename"] for f in got or []}
    return files


def collect(first, last):
    os.makedirs(CACHE, exist_ok=True)
    runs = []
    day = first
    while day <= last:
        for page in range(1, 11):  # the API serves at most 1,000 runs of one query
            got = api(f"repos/{REPO}/actions/workflows/ci.yml/runs?created={day}&per_page=100&page={page}")
            if not got or not got["workflow_runs"]:
                break
            runs += got["workflow_runs"]
        day += timedelta(days=1)

    def jobs(run):
        # A run still going, or run again later, must not be answered from the cache.
        name = f"jobs-{run['id']}-{run['run_attempt']}" if run["status"] == "completed" else None
        got = api(f"repos/{REPO}/actions/runs/{run['id']}/jobs?per_page=100&filter=all", name)
        return (run, (got or {"jobs": []})["jobs"])

    with ThreadPoolExecutor(8) as pool:
        return list(pool.map(jobs, runs))


def collect_failures(runs):
    wanted = [
        (run, job, step["name"])
        for run, jobs in runs
        for job in jobs
        for step in job.get("steps") or []
        if step["conclusion"] == "failure" and step["name"].startswith(SUITES)
    ]

    def one(item):
        run, job, step = item
        log = api(f"repos/{REPO}/actions/jobs/{job['id']}/logs", f"log-{job['id']}", text=True)
        return {"step": step, "branch": run["head_branch"], "created": run["created_at"],
                "bad": failed_files(log or ""), "diff": diff_of(run["head_branch"])}

    with ThreadPoolExecutor(8) as pool:
        return list(pool.map(one, wanted))


def self_test():
    log = (
        "t/a.t   (Wstat: 256 (exited 1) Tests: 22 Failed: 1)\n"
        "t/todo.t   (Wstat: 0 Tests: 16 Failed: 0)\n"
        "t/crash.t (Wstat: 65280 (exited 255) Tests: 0 Failed: 0)\n"
    )
    assert failed_files(log) == ["t/a.t", "t/crash.t"], failed_files(log)
    step = lambda name, ok="success": {"name": name, "conclusion": ok, "started_at": "2026-01-01T00:00:00Z",
                                       "completed_at": "2026-01-01T00:02:00Z"}
    job = lambda name, *steps, ok="success": {"name": name, "conclusion": ok, "steps": list(steps), "id": 1,
                                              "started_at": "2026-01-01T00:00:00Z",
                                              "completed_at": "2026-01-01T00:04:00Z"}
    red = [job("test-tap", step("TAP tests (prove t/)", "failure"), ok="failure"),
           job("test", step("Every half succeeded", "failure"), ok="failure")]
    runs = [({"conclusion": "failure"}, red), ({"conclusion": "success"}, [job("build", step("Build"))])]
    assert failure_table(runs)[1].split() == ["1", "1", "test-tap:", "TAP", "tests", "(prove", "t/)"]
    assert any(line.split()[:4] == ["build", "1", "33%", "4.0"] for line in time_table(runs)), time_table(runs)
    failures = [{"step": "TAP tests (prove t/)", "branch": b, "created": f"2026-01-01T0{i}:00:00Z",
                 "bad": ["t/a.t"], "diff": {"t/a.t"} if i == 0 else set()} for i, b in enumerate("xyz")]
    lines = file_tables(failures)
    assert lines[1].split() == ["TAP", "tests", "3", "1", "0", "2"], lines[1]
    assert lines[-1].split() == ["3", "2026-01-01T00:00", "2026-01-01T02:00", "t/a.t"], lines[-1]
    print("ci-review self-test: ok")


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("first", nargs="?", type=date.fromisoformat)
    parser.add_argument("last", nargs="?", type=date.fromisoformat)
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        return self_test()
    if not args.first:
        parser.error("name the first day, as YYYY-MM-DD")
    runs = collect(args.first, args.last or args.first)
    pulls = [(r, js) for r, js in runs if r["event"] == "pull_request"]
    print(f"== {len(pulls)} pull request runs, {len({r['head_branch'] for r, _ in pulls})} branches")
    print("\n".join(time_table(pulls)))
    print("\n== what failed on pull requests")
    print("\n".join(failure_table(pulls)))
    print("\n== whose test files failed")
    print("\n".join(file_tables(collect_failures(pulls))))
    print("\n== runs on main")
    for run, jobs in sorted(((r, js) for r, js in runs if r["event"] != "pull_request"),
                            key=lambda item: item[0]["created_at"]):
        steps = ", ".join(sorted(f"{j}: {s}" for j, s in failed_steps(jobs)))
        print(f"{run['created_at'][:16]}  {run['event']:17}  {str(run['conclusion']):9}  {steps}")


if __name__ == "__main__":
    main()
