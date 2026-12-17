#!/usr/bin/env python3
"""Ratchet on upward references from the compiler (issues #10779, #22524).

The compiler should not name the evaluator built on top of it: the runtime
(`Interpreter`), the VM, the builtins and TRIR. Each such edge keeps the
compiler from moving into its own crate, `crates/mutsu-compiler` (ADR-22524
D1, D6). Most of them are pure helpers or tables that live in the wrong module
and can simply move down into `crates/mutsu-core`; the rest go through a hook
table there.

Every `crate::<upper>` path in a lower-layer file counts once (a `use` of
several items through one path counts once). Per-file counts live in
scripts/layer-deps-baseline.txt and may go down, never up. A count that falls
must be re-cut, so the list only ever shrinks:

    scripts/check-layer-deps.py              # check
    scripts/check-layer-deps.py --update     # re-cut after removing an edge
    scripts/check-layer-deps.py --self-test

The layers below the compiler live in their own crates, which do not depend on
this one, so the Rust compiler enforces those boundaries and no ratchet is
needed for them: the tokenizer, the parser and the RakuAST frontend in
`crates/mutsu-syntax` (ADR-21905), and `Value`, the bytecode (`opcode`), `Env`,
the GC and the leaf tables in `crates/mutsu-core` (ADR-22524). When the
compiler moves out too, this script goes.

Test code is excluded the same way scripts/check-panic-surface.py excludes it,
and so are comments and string literals.
"""
from __future__ import annotations

import importlib.util
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "src"
BASELINE = ROOT / "scripts" / "layer-deps-baseline.txt"

_spec = importlib.util.spec_from_file_location(
    "panic_surface", ROOT / "scripts" / "check-panic-surface.py"
)
assert _spec and _spec.loader
_ps = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_ps)

# The files that move to `crates/mutsu-compiler` (ADR-22524 D1), relative to
# src/. A module joins this list when the split decides it moves.
LOWER = [
    "compiler",
    "lexical_builtin_op.rs",
    "outer_frame_vars.rs",
    "coverage_log.rs",
    "trir_compile.rs",
    "trir_compile",
]
# lib.rs's re-exports of evaluator items, reachable as `crate::<Name>`.
EVALUATOR_REEXPORTS = ["Interpreter", "Entry", "interpreter"]


def compiler_module_names() -> set[str]:
    return {Path(m).stem for m in LOWER}


def upper_names(lib_rs: str | None = None) -> list[str]:
    """Every module `lib.rs` declares that does not move with the compiler:
    the evaluator and its glue. Modules re-exported from the lower crates
    (`use mutsu_core::value;`) are not declared, so they never count."""
    if lib_rs is None:
        lib_rs = (SRC / "lib.rs").read_text(encoding="utf-8")
    masked = _ps.blank_test_regions(_ps.mask_non_code(lib_rs))
    mods = set(re.findall(r"^\s*(?:pub(?:\([a-z]+\))?\s+)?mod\s+(\w+)\s*[;{]", masked, re.M))
    return sorted((mods - compiler_module_names()) | set(EVALUATOR_REEXPORTS))


def upper_re(names: list[str]) -> re.Pattern[str]:
    return re.compile(r"\bcrate::(?:" + "|".join(names) + r")\b")


def count_masked(src: str, names: list[str]) -> int:
    masked = _ps.blank_test_regions(_ps.mask_non_code(src))
    return len(upper_re(names).findall(masked))


def lower_files() -> list[Path]:
    out: list[Path] = []
    for root in LOWER:
        p = SRC / root
        if p.is_dir():
            out.extend(sorted(p.rglob("*.rs")))
        elif p.is_file():
            out.append(p)
    return out


def current_counts() -> dict[str, int]:
    skip = _ps.test_only_module_files()
    names = upper_names()
    counts: dict[str, int] = {}
    for path in lower_files():
        if path.resolve() in skip:
            continue
        n = count_masked(path.read_text(encoding="utf-8"), names)
        if n:
            counts[path.relative_to(ROOT).as_posix()] = n
    return counts


def read_baseline(path: Path = BASELINE) -> dict[str, int]:
    counts: dict[str, int] = {}
    if not path.exists():
        return counts
    for line in path.read_text(encoding="utf-8").splitlines():
        body = line.split("#", 1)[0].strip()
        if body:
            path, n = body.split()[:2]
            counts[path] = int(n)
    return counts


HEADER = """\
# References from the files that move to crates/mutsu-compiler to the
# evaluator (crate::runtime / vm / builtins / trir / Interpreter and the other
# modules lib.rs declares), per file. See scripts/check-layer-deps.py and
# ADR-22524 D6. Format: <path> <count>
# Counts may only go down: move the helper down, or route the call through a
# trait, and re-cut with
#   scripts/check-layer-deps.py --update
"""


def write_baseline(counts: dict[str, int], path: Path = BASELINE, header: str = HEADER) -> None:
    width = max((len(p) for p in counts), default=0)
    lines = [header]
    for p in sorted(counts):
        lines.append(f"{p.ljust(width)} {counts[p]:>3}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def self_test() -> int:
    lib_rs = """
pub mod runtime;
pub(crate) mod vm;
mod compiler;
use mutsu_core::value;
#[cfg(test)]
mod core_tests;
"""
    names = upper_names(lib_rs)
    if "compiler" in names or "value" in names or "core_tests" in names or "vm" not in names:
        print(f"check-layer-deps: self-test got upper names {names}", file=sys.stderr)
        return 1
    snippet = """
use crate::runtime::{A, B};
use crate::value::Value;
fn f(i: &crate::Interpreter) { crate::vm::x(); crate::compiler::y(); }
// crate::vm::commented
fn s() -> &'static str { "crate::runtime::in_a_string" }
#[cfg(test)]
mod tests { use crate::runtime::T; }
"""
    n = count_masked(snippet, names)
    if n != 3:
        print(f"check-layer-deps: self-test expected 3, got {n}", file=sys.stderr)
        return 1
    print("check-layer-deps: self-test ok")
    return 0


def main(argv: list[str]) -> int:
    if "--self-test" in argv:
        return self_test()
    boundaries = [
        ("upward", current_counts(), BASELINE, HEADER),
    ]
    if "--init" in argv:
        for label, current, path, header in boundaries:
            write_baseline(current, path, header)
            print(f"{label} baseline written: {sum(current.values())} references in {len(current)} files")
        return 0
    if "--update" in argv:
        status = 0
        for label, current, path, header in boundaries:
            allowed = read_baseline(path)
            grown = {p: n for p, n in current.items() if n > allowed.get(p, 0)}
            if grown:
                for p, n in sorted(grown.items()):
                    print(f"check-layer-deps: {p} has {n} {label} (allowed {allowed.get(p, 0)});"
                          " --update only shrinks the list", file=sys.stderr)
                status = 1
                continue
            write_baseline(current, path, header)
            print(f"{label} baseline re-cut: {sum(current.values())} references in {len(current)} files")
        return status

    failed = False
    for label, current, path, _ in boundaries:
        allowed = read_baseline(path)
        for p in sorted(set(current) | set(allowed)):
            n, a = current.get(p, 0), allowed.get(p, 0)
            if n > a:
                failed = True
                print(f"check-layer-deps: {p}: {n} {label} reference(s), allowed {a}",
                      file=sys.stderr)
            elif n < a:
                failed = True
                print(f"check-layer-deps: {p}: {label} fell from {a} to {n} -- re-cut:\n"
                      "  scripts/check-layer-deps.py --update", file=sys.stderr)
        if not failed:
            print(f"check-layer-deps: {sum(current.values())} {label} references in "
                  f"{len(current)} files (all in the baseline)")
    if failed:
        print(__doc__.split("\n\n", 2)[1], file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
