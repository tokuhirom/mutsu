#!/usr/bin/env python3
"""Which open PRs change the same place as this one, and which lands first.

Two PRs that edit the same lines end in a conflict, and two that edit the same
function can merge cleanly into a broken `main`, because each was only tested
without the other. This prints, for PR <n>, every open PR with a hunk within 20
lines of one of its hunks. The PR opened first (the lower number) lands first,
so any two threads that run this get the same answer without asking each other.
What to do with the answer: AGENTS.md, "PR workflow", step 3.

Usage: scripts/pr-overlap.py <n>        (one API call per open PR and 100 files)
       scripts/pr-overlap.py --self-test

Exit status: 0 nothing to wait for, 3 an earlier PR should land first,
1 or 2 an error. Only `gh` with read access to the repository is needed.
"""

import argparse
import json
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

REPO = "tokuhirom/mutsu"
NEAR = 20
HUNK = re.compile(r"^@@ -(\d+)(?:,(\d+))? ", re.M)


def api(path):
    done = subprocess.run(["gh", "api", path], capture_output=True, text=True)
    if done.returncode != 0:
        sys.exit(f"pr-overlap: gh api {path}: {done.stderr.strip()}")
    return json.loads(done.stdout)


def pages(path):
    sep = "&" if "?" in path else "?"
    out, page = [], 1
    while True:
        got = api(f"{path}{sep}per_page=100&page={page}")
        out += got
        if len(got) < 100:
            return out
        page += 1


def hunks(file):
    """(first, last) lines on the base side; None when GitHub sends no patch."""
    if not file.get("patch"):
        return None
    return [
        (int(start), int(start) + int(count or 1))
        for start, count in HUNK.findall(file["patch"])
    ]


def changed(files):
    out = {}
    for file in files:
        # A rename is a change of the whole old file.
        if file.get("previous_filename"):
            out[file["previous_filename"]] = None
        out[file["filename"]] = hunks(file)
    return out


def near(a, b):
    if a is None or b is None:
        return True
    return any(x[0] < y[1] + NEAR and y[0] < x[1] + NEAR for x in a for y in b)


def overlap(mine, theirs):
    return sorted(f for f in mine if f in theirs and near(mine[f], theirs[f]))


def self_test():
    def f(name, patch, **more):
        return {"filename": name, "patch": patch, **more}

    a = changed([f("a.rs", "@@ -10,5 +10,6 @@ fn x\n+ @@ -900,1 no\n@@ -200 +201 @@")])
    assert a == {"a.rs": [(10, 15), (200, 201)]}, a
    assert overlap(a, changed([f("a.rs", "@@ -30,2 +30,2 @@")])) == ["a.rs"]
    assert overlap(a, changed([f("a.rs", "@@ -100,2 +100,2 @@")])) == []
    assert overlap(a, changed([f("b.rs", "@@ -10,5 +10,5 @@")])) == []
    assert overlap(a, changed([f("a.rs", None)])) == ["a.rs"]
    moved = changed([f("b.rs", "@@ -1 +1 @@", previous_filename="a.rs")])
    assert overlap(a, moved) == ["a.rs"]
    print("pr-overlap: self-test ok")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("pr", type=int, nargs="?")
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        return self_test()
    if args.pr is None:
        parser.error("give a PR number")

    base = f"repos/{REPO}/pulls"
    mine = changed(pages(f"{base}/{args.pr}/files"))
    others = [
        p for p in pages(f"{base}?state=open") if p["number"] != args.pr and not p["draft"]
    ]
    with ThreadPoolExecutor(8) as pool:
        files = list(pool.map(lambda p: pages(f"{base}/{p['number']}/files"), others))

    wait = False
    for pr, theirs in sorted(zip(others, files), key=lambda x: x[0]["number"]):
        shared = overlap(mine, changed(theirs))
        if not shared:
            continue
        first = pr["number"] < args.pr
        wait |= first
        auto = "on" if pr.get("auto_merge") else "off"
        print(f"#{pr['number']} {'lands first' if first else 'waits for this one'}"
              f" (auto-merge {auto}): {pr['title']}")
        for name in shared:
            print(f"    {name}")
    if not wait:
        print(f"#{args.pr}: no earlier open PR changes the same place")
    return 3 if wait else 0


if __name__ == "__main__":
    sys.exit(main())
