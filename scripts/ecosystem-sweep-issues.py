#!/usr/bin/env python3
"""File one GitHub issue per distribution a sweep left failing.

Both corpus sweeps end with a ledger of per-distribution records: the fez sweep
on `ecosystem-data` (`ecosystem/dists/`), the REA-only sweep on `rea-data`
(`rea/dists/`). The rollups list what got worse since the run before, but that
list only compares a distribution measured at the same version in two adjacent
runs, so it never shows a failure that lasts more than one run, a new release
that fails, a new distribution, or one whose rakudo baseline just appeared.
This closes that gap from the other side: every in-scope distribution that is
not green gets an open issue, whatever its history, and the issue goes away
when the distribution is green again.

    python3 scripts/ecosystem-sweep-issues.py --kind fez --records ecosystem/dists \
        [--run-url URL] [--dry-run]
    python3 scripts/ecosystem-sweep-issues.py --self-test

The rules:

- A distribution is failing when it is not in `ecosystem/exclude.txt` and its
  status is `partial`, `red` or `blocked_load`. Files listed in
  `ecosystem/accepted-divergences.toml` were already graded `accepted` by the
  sweep, so a distribution whose only differences are accepted is green.
  `blocked_dep` (a dependency missing from the index) and `no_baseline`
  (rakudo fails too) are not mutsu's to fix and file nothing.
- Each issue carries the marker `<!-- eco-sweep-dist: KIND:DIST -->` and the
  `eco-sweep` label; that pair is how the next run finds it, so no state is
  kept in the repository.
- A failing distribution with no open issue gets one (labels `todo:ticket`,
  `ecosystem`, `lane:core`, `tier:S`, `eco-sweep`), up to `--max-new` per
  run. A sweep cannot tell which code a failing distribution touches, so the
  lane is the default `lane:core` from docs/lanes.md; triage moves it. One that already has an issue gets a comment only when what fails
  changed (status, failing files or first failures).
- An open issue whose distribution is now green, excluded, or no longer in the
  ledger is closed with a comment.
- A failing distribution whose issue was closed after the measured mutsu commit
  was made is not filed again: the fix that closed it is newer than the binary
  this sweep ran, so the failure says nothing yet. The next sweep files it if a
  binary that has the fix still fails.

Triage of a filed issue: fix it in mutsu, or, when the failure is not mutsu's
(the distribution's own bug, a dependency on rakudo internals), record it in
`accepted-divergences.toml` or `exclude.txt` with the reason; either way the
next sweep closes the issue.

The GitHub calls go through `gh api` (GH_TOKEN in CI).
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ecosystem_common as eco  # noqa: E402

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
EXCLUDE_LIST = os.path.join(REPO, "ecosystem", "exclude.txt")

FAILING = ("red", "partial", "blocked_load")
LABEL = "eco-sweep"
# The lane must be one docs/lanes.md lists, or scripts/next-issue never
# offers the issue (#22975); the self-test checks it.
LABELS = ["todo:ticket", "ecosystem", "lane:core", "tier:S", LABEL]
LANES_DOC = os.path.join(REPO, "docs", "lanes.md")
MARKER = re.compile(r"<!-- eco-sweep-dist: (\w+):(.+?) -->")
SIG = re.compile(r"<!-- eco-sweep-sig: ([0-9a-f]+) -->")
FOOTER = "\n\n---\n_Filed by `scripts/ecosystem-sweep-issues.py` at the end of a sweep._\n"
WHERE = {
    "fez": ("ecosystem-data", "ecosystem/dists/", "scripts/ecosystem-ledger.sh pull"),
    "rea": ("rea-data", "rea/dists/", "git fetch origin rea-data"),
}


# ---------------------------------------------------------------- the records

def failing_files(record: dict) -> list[dict]:
    """The baseline files that are not at parity: `[{path, cmp, first_failure, ...}]`."""
    out = []
    for f in record.get("files") or []:
        if f.get("cmp") not in ("partial", "regression"):
            continue
        m, r = f.get("mutsu") or {}, f.get("raku") or {}
        out.append({
            "path": f.get("path", "?"),
            "cmp": f.get("cmp"),
            "first_failure": (m.get("first_failure") or "")[:200],
            "mutsu": f"{m.get('ok', '?')}/{m.get('plan', '?')} {m.get('verdict', '?')}",
            "raku": f"{r.get('ok', '?')}/{r.get('plan', '?')} {r.get('verdict', '?')}",
        })
    return out


def load_failures(record: dict) -> list[str]:
    """`module: detail` for each module that did not load (blocked_load)."""
    return [f"{module}: {detail}"[:200]
            for module, detail in sorted((record.get("load") or {}).items())
            if detail not in ("ok", "raku_also_fails")]


def failing(records: list[dict], exclude: dict) -> dict[str, dict]:
    """`{dist: record}` of the in-scope distributions that are not green."""
    return {r["dist"]: r for r in records
            if r.get("status") in FAILING
            and not eco.is_excluded(exclude, r.get("dist"), r.get("version"))}


def signature(record: dict) -> str:
    """A digest of what fails, so an unchanged failure is not commented again."""
    key = [record.get("status"),
           [(f["path"], f["first_failure"]) for f in failing_files(record)],
           load_failures(record)]
    return hashlib.sha1(json.dumps(key, sort_keys=True).encode()).hexdigest()[:12]


def describe(kind: str, record: dict, run_url: str) -> str:
    """The part of an issue body or comment that says what fails."""
    m = record.get("measured") or {}
    lines = [f"`{record['dist']}` {record.get('version', '?')} is **{record.get('status')}** "
             f"in the {kind} sweep (mutsu `{(m.get('mutsu_commit') or '?')[:12]}`, "
             f"rakudo {m.get('raku_version') or '?'}, measured {m.get('date') or '?'})."]
    if run_url:
        lines.append(f"Run: {run_url}")
    files = failing_files(record)
    if files:
        lines += ["", "| file | cmp | mutsu | raku | first failure |", "|---|---|---|---|---|"]
        for f in files:
            ff = f["first_failure"].replace("|", "\\|").replace("\n", " ")
            lines.append(f"| `{f['path']}` | {f['cmp']} | {f['mutsu']} | {f['raku']} | {ff} |")
    loads = load_failures(record)
    if loads:
        lines += ["", "Modules that did not load:", ""] + [f"- `{x}`" for x in loads]
    return "\n".join(lines)


def issue_body(kind: str, record: dict, run_url: str) -> str:
    branch, path, fetch = WHERE[kind]
    dist = record["dist"]
    return "\n".join([
        f"<!-- eco-sweep-dist: {kind}:{dist} -->",
        f"<!-- eco-sweep-sig: {signature(record)} -->",
        describe(kind, record, run_url),
        "",
        "## Triage",
        "",
        "- A mutsu bug: fix it; the next sweep closes this issue when the distribution is green.",
        "- Not mutsu's (the distribution's own bug, rakudo internals, the host): record the "
        "file in `ecosystem/accepted-divergences.toml` or the distribution in "
        "`ecosystem/exclude.txt` with the reason, then close this issue.",
        "",
        f"The record is on the `{branch}` branch under `{path}` (`{fetch}`). Reproduce with "
        f"`python3 scripts/ecosystem-sweep.py --only '{dist}' --output-dir tmp/eco`.",
    ]) + FOOTER


def title(kind: str, record: dict) -> str:
    return f"eco-sweep ({kind}): {record['dist']} is {record.get('status')}"


# ---------------------------------------------------------------- the plan

def plan(kind: str, current: dict[str, dict], measured: set[str], issues: list[dict],
         run_url: str = "", max_new: int = 20, closed: list[dict] = (),
         commit_time=lambda sha: None) -> list[tuple]:
    """What to do: `[("create", dist, title, body) | ("comment", number, body)
    | ("close", number, body) | ("skip", dist, number)]`, given the failing
    records, every distribution the ledger measured, the open `eco-sweep`
    issues (`number`, `body`), the recently closed ones (also `closed_at`), and
    `commit_time(sha)`, the ISO-8601 UTC time of a mutsu commit or None."""
    open_by_dist: dict[str, dict] = {}
    for issue in issues:
        m = MARKER.search(issue.get("body") or "")
        if m and m.group(1) == kind:
            open_by_dist.setdefault(m.group(2), issue)
    last_closed: dict[str, dict] = {}
    for issue in closed:
        m = MARKER.search(issue.get("body") or "")
        if m and m.group(1) == kind and issue.get("closed_at"):
            prev = last_closed.get(m.group(2))
            if prev is None or issue["closed_at"] > prev["closed_at"]:
                last_closed[m.group(2)] = issue
    actions = []
    new = 0
    for dist, record in sorted(current.items(), key=lambda kv: kv[0].lower()):
        issue = open_by_dist.get(dist)
        if issue is None:
            fixed = last_closed.get(dist)
            if fixed is not None:
                built = commit_time((record.get("measured") or {}).get("mutsu_commit") or "")
                if built and fixed["closed_at"] > built:
                    actions.append(("skip", dist, fixed["number"]))
                    continue
            if new < max_new:
                actions.append(("create", dist, title(kind, record),
                                issue_body(kind, record, run_url)))
            new += 1
            continue
        sigs = SIG.findall(issue.get("body") or "") + issue.get("comment_sigs", [])
        sig = signature(record)
        if not sigs or sigs[-1] != sig:
            actions.append(("comment", issue["number"],
                            f"<!-- eco-sweep-sig: {sig} -->\nWhat fails changed.\n\n"
                            + describe(kind, record, run_url) + FOOTER))
    for dist, issue in sorted(open_by_dist.items()):
        if dist in current:
            continue
        why = ("is green now" if dist in measured
               else "is out of scope or no longer in the ledger")
        actions.append(("close", issue["number"],
                        f"`{dist}` {why} in the {kind} sweep"
                        + (f" ({run_url})" if run_url else "") + "; closing." + FOOTER))
    if new > max_new:
        print(f"{new - max_new} more failing distribution(s) not filed this run "
              f"(--max-new {max_new})", file=sys.stderr)
    return actions


# ---------------------------------------------------------------- GitHub

def gh(*args: str, body: dict | None = None) -> object:
    cmd = ["gh", "api", *args]
    proc = subprocess.run(cmd + (["--input", "-"] if body is not None else []),
                          input=json.dumps(body) if body is not None else None,
                          capture_output=True, text=True)
    if proc.returncode != 0:
        raise RuntimeError(f"gh api {' '.join(args)}: {proc.stderr.strip()}")
    return json.loads(proc.stdout) if proc.stdout.strip() else None


def open_issues(repo: str) -> list[dict]:
    out, page = [], 1
    while True:
        batch = gh(f"repos/{repo}/issues?labels={LABEL}&state=open&per_page=100&page={page}")
        batch = [i for i in batch if "pull_request" not in i]
        out += batch
        if len(batch) < 100:
            break
        page += 1
    for issue in out:
        if issue.get("comments"):
            comments = gh(f"repos/{repo}/issues/{issue['number']}/comments?per_page=100")
            issue["comment_sigs"] = [s for c in comments for s in SIG.findall(c.get("body") or "")]
    return out


def closed_issues(repo: str) -> list[dict]:
    """The most recently closed `eco-sweep` issues (one page is enough: only an
    issue closed after the sweep's binary was built matters)."""
    batch = gh(f"repos/{repo}/issues?labels={LABEL}&state=closed"
               "&sort=updated&direction=desc&per_page=100")
    return [i for i in batch if "pull_request" not in i]


def commit_timer(repo: str):
    """`sha -> committer date (ISO-8601 UTC)`, or None when GitHub does not know it."""
    cache: dict[str, str | None] = {}

    def at(sha: str) -> str | None:
        if not sha:
            return None
        if sha not in cache:
            try:
                cache[sha] = gh(f"repos/{repo}/commits/{sha}")["commit"]["committer"]["date"]
            except (RuntimeError, KeyError, TypeError):
                cache[sha] = None
        return cache[sha]
    return at


def apply(repo: str, actions: list[tuple]) -> None:
    try:
        gh(f"repos/{repo}/labels", "-X", "POST", body={
            "name": LABEL, "color": "c5def5",
            "description": "Filed by the ecosystem sweep for a failing distribution"})
    except RuntimeError:
        pass  # it exists
    for action in actions:
        if action[0] == "create":
            _, dist, t, body = action
            issue = gh(f"repos/{repo}/issues", "-X", "POST",
                       body={"title": t, "body": body, "labels": LABELS})
            print(f"filed #{issue['number']} {t}")
        elif action[0] == "skip":
            _, dist, number = action
            print(f"not refiling {dist}: #{number} was closed after this binary was built")
        elif action[0] == "comment":
            _, number, body = action
            gh(f"repos/{repo}/issues/{number}/comments", "-X", "POST", body={"body": body})
            print(f"commented on #{number}")
        else:
            _, number, body = action
            gh(f"repos/{repo}/issues/{number}/comments", "-X", "POST", body={"body": body})
            gh(f"repos/{repo}/issues/{number}", "-X", "PATCH",
               body={"state": "closed", "state_reason": "completed"})
            print(f"closed #{number}")


# ---------------------------------------------------------------- main

def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--kind", choices=sorted(WHERE))
    ap.add_argument("--records", help="the ledger's dists directory")
    ap.add_argument("--repo", default=os.environ.get("GITHUB_REPOSITORY", "tokuhirom/mutsu"))
    ap.add_argument("--run-url", default="")
    ap.add_argument("--max-new", type=int, default=20)
    ap.add_argument("--dry-run", action="store_true", help="print the plan, change nothing")
    ap.add_argument("--self-test", action="store_true")
    args = ap.parse_args()
    if args.self_test:
        return _self_test()
    if not (args.kind and args.records):
        ap.error("--kind and --records are required")
    records = eco.load_records(args.records)
    if not records:
        sys.exit(f"no records under {args.records}; refusing to close every issue")
    exclude = eco.load_exclude(EXCLUDE_LIST)
    current = failing(records, exclude)
    measured = {r["dist"] for r in records
                if not eco.is_excluded(exclude, r.get("dist"), r.get("version"))}
    actions = plan(args.kind, current, measured, open_issues(args.repo),
                   args.run_url, args.max_new, closed_issues(args.repo),
                   commit_timer(args.repo))
    print(f"{args.kind}: {len(current)} failing distribution(s); "
          + ", ".join(f"{n} {k}" for k, n in
                      sorted(_count(a[0] for a in actions).items())) or "nothing to do")
    if args.dry_run:
        for a in actions:
            print(a[0], a[1], a[2] if a[0] == "create" else "")
        return 0
    apply(args.repo, actions)
    return 0


def _count(items) -> dict[str, int]:
    out: dict[str, int] = {}
    for i in items:
        out[i] = out.get(i, 0) + 1
    return out


def _self_test() -> int:
    failures = 0

    def check(name, cond):
        nonlocal failures
        print(("ok    " if cond else "FAIL  ") + name)
        failures += 0 if cond else 1

    with open(LANES_DOC, encoding="utf-8") as f:
        listed = set(re.findall(r"^\| \d+ \| `(lane:[\w-]+)`", f.read(), re.M))
    for label in LABELS:
        if label.startswith("lane:"):
            check(f"{label} is a lane docs/lanes.md lists", label in listed)

    def rec(dist, status, first="boom", version="1"):
        files = [{"path": "t/a.t", "cmp": "parity", "mutsu": {}, "raku": {}}]
        if status in ("partial", "red"):
            files.append({"path": "t/b.t", "cmp": "partial",
                          "mutsu": {"ok": 1, "plan": 2, "verdict": "fail", "first_failure": first},
                          "raku": {"ok": 2, "plan": 2, "verdict": "pass"}})
        return {"dist": dist, "version": version, "status": status, "files": files,
                "measured": {"mutsu_commit": "abc", "date": "2026-12-17"}}

    records = [rec("A", "green"), rec("B", "partial"), rec("C", "red"),
               rec("D", "blocked_dep"), rec("E", "no_baseline"), rec("X", "partial")]
    exclude = {"X": (None, "rakudo internals")}
    cur = failing(records, exclude)
    check("partial and red fail; green, blocked_dep, no_baseline and excluded do not",
          sorted(cur) == ["B", "C"])

    acts = plan("fez", cur, {"A", "B", "C", "D", "E"}, [])
    check("each failing dist without an issue gets one",
          [(a[0], a[1]) for a in acts] == [("create", "B"), ("create", "C")])
    check("the body carries the marker and the first failure",
          "<!-- eco-sweep-dist: fez:B -->" in acts[0][3] and "boom" in acts[0][3])

    issues = [{"number": 1, "body": acts[0][3]},
              {"number": 2, "body": issue_body("fez", rec("C", "partial", "old"), "")},
              {"number": 3, "body": issue_body("fez", rec("A", "partial"), "")},
              {"number": 4, "body": issue_body("rea", rec("B", "partial"), "")},
              {"number": 5, "body": issue_body("fez", rec("Z", "partial"), "")}]
    acts = plan("fez", cur, {"A", "B", "C", "D", "E"}, issues)
    kinds = {(a[0], a[1]) for a in acts}
    check("an unchanged failure is left alone", not any(a[1] == 1 for a in acts))
    check("a changed failure gets a comment", ("comment", 2) in kinds)
    check("a green dist's issue is closed", ("close", 3) in kinds)
    check("another kind's issue is not touched", not any(a[1] == 4 for a in acts))
    check("a dist gone from the ledger is closed", ("close", 5) in kinds)
    check("nothing is filed twice", not any(a[0] == "create" for a in acts))

    issues[1]["comment_sigs"] = [signature(cur["C"])]
    acts = plan("fez", cur, {"A", "B", "C"}, issues)
    check("a comment's signature counts as the latest",
          not any(a[0] == "comment" and a[1] == 2 for a in acts))

    acts = plan("fez", cur, set(cur), [], max_new=1)
    check("--max-new caps the new issues", len([a for a in acts if a[0] == "create"]) == 1)

    closed = [{"number": 9, "closed_at": "2026-12-17T01:21:31Z",
               "body": issue_body("fez", rec("B", "partial"), "")},
              {"number": 8, "closed_at": "2026-12-17T01:00:00Z",
               "body": issue_body("fez", rec("C", "partial"), "")}]
    built = {"abc": "2026-12-17T01:10:00Z"}.get
    acts = plan("fez", cur, set(cur), [], closed=closed, commit_time=built)
    check("an issue closed after the binary was built is not refiled",
          ("skip", "B", 9) in acts and not any(a[:2] == ("create", "B") for a in acts))
    check("an issue closed before the binary was built is refiled",
          any(a[:2] == ("create", "C") for a in acts))
    acts = plan("fez", cur, set(cur), [], closed=closed)
    check("an unknown commit time refiles", any(a[:2] == ("create", "B") for a in acts))

    blocked = {"dist": "L", "version": "1", "status": "blocked_load",
               "load": {"L": "Could not find Foo", "M": "ok"}}
    check("a blocked_load body names the module that failed",
          "L: Could not find Foo" in describe("fez", blocked, "")
          and "M: ok" not in describe("fez", blocked, ""))
    print("FAILED" if failures else "all ok")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
