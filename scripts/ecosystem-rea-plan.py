#!/usr/bin/env python3
"""Resolve and report the REA-only target set before a sweep starts."""

import argparse
import json
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import ecosystem_common as eco  # noqa: E402


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--prefix", default="")
    parser.add_argument("--only", default="")
    args = parser.parse_args()
    index = eco.load_index()
    names = sorted(index.rea_targets)
    if args.prefix:
        prefix = args.prefix.upper()
        names = [name for name in names
                 if (name[0].upper() if name[0].isascii() and name[0].isalpha()
                     else "_") == prefix]
    if args.only:
        requested = {item for item in args.only.replace(",", " ").split()}
        missing = sorted(requested - set(index.rea_targets))
        if missing:
            parser.error("not REA-only targets: " + ", ".join(missing))
        names = sorted(set(names) & requested)
    plan = {"targets": names, "count": len(names), "index": index.snapshot}
    print(json.dumps(plan, indent=2, sort_keys=True))
    if os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a", encoding="utf-8") as summary:
            summary.write(f"## REA-only sweep plan\n\nTargets: **{len(names)}**\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
