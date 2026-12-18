#!/usr/bin/env python3
"""Split a callgrind profile's self cost into NaN-box tag decode and refcount/drop.

ADR-22594's close condition is "tag decode <= 6% of instructions" on three of
Anton's application benchmarks. This script makes that number reproducible from
one `callgrind.out.*` file of a profiling build:

    valgrind --tool=callgrind --callgrind-out-file=tmp/cg.out \\
        target/profiling/mutsu script.raku
    python3 scripts/nanbox-cost-split.py tmp/cg.out

Tag decode is the self cost of
  * the lines of `crates/mutsu-core/src/value/nanbox/mod.rs` whose text decodes
    a word's kind (`page`, `KIND_PAGE_BASE`, `kind_from_u8`, `match kind`,
    `SUB_MASK`, `word_kind_in_mask`), and
  * every line of `nanbox/peek.rs` and `nanbox/peek_typed.rs`.
Refcount / drop is the self cost of `nanbox/deep_drop.rs`, `gc_ptr.rs`, and of
functions whose name contains `CloneBump`, `Release` or `release_gc`.

Only the first event (Ir unless the run asked for others) is counted.
"""

import argparse
import re
import sys
from pathlib import Path

DECODE_LINE = re.compile(r"\bpage\b|KIND_PAGE_BASE|kind_from_u8|match kind|SUB_MASK|word_kind_in_mask")
DECODE_FILES = ("nanbox/peek.rs", "nanbox/peek_typed.rs")
DECODE_LINE_FILE = "nanbox/mod.rs"
DROP_FILES = ("nanbox/deep_drop.rs", "/gc_ptr.rs")
DROP_FNS = ("CloneBump", "Release", "release_gc")


def source_line_texts(repo: Path, rel_suffix: str) -> dict[int, str]:
    for path in repo.rglob("*.rs"):
        if str(path).endswith(rel_suffix) and "target" not in path.parts:
            return dict(enumerate(path.read_text().splitlines(), start=1))
    return {}


def parse(path: Path):
    """Yield (file, fn, line, cost) for every self-cost line of a callgrind file."""
    names: dict[tuple[str, str], str] = {}
    positions = ["line"]
    cur_file = cur_fn = ""
    last = [0, 0]
    skip_next = False
    comp = re.compile(r"^(fl|fi|fe|fn|cfi|cfl|cfn|ob|cob)=(?:\((\d+)\))?\s*(.*)$")

    def resolve(kind: str, ident: str | None, name: str) -> str:
        group = "fn" if kind.endswith("fn") else ("ob" if kind.endswith("ob") else "fl")
        if ident is not None:
            if name:
                names[(group, ident)] = name
                return name
            return names.get((group, ident), "?")
        return name

    with path.open(errors="replace") as fh:
        for raw in fh:
            line = raw.rstrip("\n")
            if not line:
                continue
            if line.startswith("positions:"):
                positions = line.split(":", 1)[1].split()
                last = [0] * len(positions)
                continue
            m = comp.match(line)
            if m:
                kind, ident, name = m.groups()
                value = resolve(kind, ident, name)
                if kind in ("fl", "fi", "fe"):
                    cur_file = value
                elif kind == "fn":
                    cur_fn = value
                continue
            if line.startswith("calls="):
                skip_next = True
                continue
            c = line[0]
            if not (c.isdigit() or c in "+-*"):
                continue
            parts = line.split()
            npos = len(positions)
            if len(parts) < npos:
                continue
            for i in range(npos):
                tok = parts[i]
                if tok == "*":
                    val = last[i]
                elif tok[0] in "+-":
                    val = last[i] + int(tok)
                else:
                    val = int(tok, 0)
                last[i] = val
            if skip_next:
                skip_next = False
                continue
            cost = int(parts[npos]) if len(parts) > npos else 0
            li = positions.index("line") if "line" in positions else 0
            yield cur_file, cur_fn, last[li], cost


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("profile", type=Path, help="callgrind.out file")
    ap.add_argument("--repo", type=Path, default=Path(__file__).resolve().parent.parent)
    args = ap.parse_args()

    mod_lines = source_line_texts(args.repo, "crates/mutsu-core/src/value/" + DECODE_LINE_FILE)
    if not mod_lines:
        print(f"cannot find {DECODE_LINE_FILE} under {args.repo}", file=sys.stderr)
        return 1
    decode_mod_lines = {n for n, text in mod_lines.items() if DECODE_LINE.search(text)}

    total = decode = drop = 0
    for file, fn, line, cost in parse(args.profile):
        total += cost
        if any(fn_part in fn for fn_part in DROP_FNS) or file.endswith(DROP_FILES):
            drop += cost
        elif file.endswith(DECODE_FILES):
            decode += cost
        elif file.endswith(DECODE_LINE_FILE) and "value/" + DECODE_LINE_FILE in file.replace("\\", "/") and line in decode_mod_lines:
            decode += cost

    if total == 0:
        print("no cost lines found", file=sys.stderr)
        return 1
    print(f"total        {total:>16,}")
    print(f"tag decode   {decode:>16,}  {100.0 * decode / total:5.1f}%")
    print(f"refcount/drop{drop:>16,}  {100.0 * drop / total:5.1f}%")
    return 0


if __name__ == "__main__":
    sys.exit(main())
