#!/usr/bin/env python3
"""Ratchet on upward references from the lower layers (issue #10779).

The lower layers -- the AST, the parser, `Value`, the bytecode (`opcode`),
`Env` and the GC -- should not name the layers built on top of them: the
runtime (`Interpreter`), the VM, the compiler and the builtins. Each such edge
is a module-dependency cycle, and the cycles are what keep the crate from
being split. Most of them are pure helpers or tables that live in the wrong
module and can simply move down; the essential ones (Raku runs code at parse
time: BEGIN, slangs, EVAL) are to go through a narrow trait instead of naming
`Interpreter`.

Every `crate::<upper>` path in a lower-layer file counts once (a `use` of
several items through one path counts once). Per-file counts live in
scripts/layer-deps-baseline.txt and may go down, never up. A count that falls
must be re-cut, so the list only ever shrinks:

    scripts/check-layer-deps.py              # check
    scripts/check-layer-deps.py --update     # re-cut after removing an edge
    scripts/check-layer-deps.py --self-test

The tokenizer, the parser and the RakuAST frontend live in
`crates/mutsu-syntax` (ADR-21905), which does not depend on this crate, so the
compiler enforces that boundary and no ratchet is needed for it.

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

# Lower-layer roots (directories and single-file modules), relative to src/.
LOWER = [
    "ast", "ast.rs", "parser", "value", "opcode.rs", "env.rs", "env", "gc",
    # Leaf modules below all of them: name and key construction (including the
    # sigil-less constant term keys), native type names, and the Unicode
    # tables the parser reads.
    "symbol.rs", "qualified.rs", "type_id.rs", "meta_ns.rs", "lvalue_call.rs", "str_scan.rs", "numeral_text.rs", "type_smiley.rs", "grapheme_break.rs", "grapheme_break_data.rs", "grapheme_index.rs",
    "native_types.rs", "term_names.rs", "ucd", "stats_gate.rs",
    # The built-in types' static MRO/roles catalog (ADR-0051).
    "builtin_types",
    # Platform shims: thread/clock abstraction and the wasm32 cooperative
    # scheduler.
    "thread_compat.rs", "wasm_sched.rs",
    # Tables the RakuAST frontend reads, moved below it (ADR-15760 slice P).
    "op_names.rs", "known_types.rs", "builtin_functions.rs",
    # The bareword-term tables the parser reads (#10779).
    "known_compound_types.rs", "builtin_enum_consts.rs",
    "core_infix_names.rs", "c_types.rs",
    # Parameter-binding shapes the bytecode and closures carry (#10779).
    "param_bind_shape.rs", "const_pool_stats.rs", "routine_scans.rs",
    "scheduler_host.rs", "opcode_sites.rs",
    # Compile-time state the bytecode carries or mints from (#10779).
    "compile_session.rs", "lex_scope.rs", "regex_source_scan.rs", "regex_syntax",
    "regex_diagnostics.rs",
    "regex_named_lookup.rs", "trir_ir",
    # The supply serialize-group lock the promise wake path takes (#10779).
    "supply_serialize.rs",
    # The plan slot a deferred map/grep Seq carries (#10779).
    "map_grep_plan_data.rs",
    # The RakuAST frontend: the parser builds its nodes and lowers them where
    # they are built (ADR-15760), so it is a lower layer too. It sits above the
    # parser, which it may name.
    "rakuast",
]
# Modules above every lower layer. `crate::Interpreter` is lib.rs's re-export.
UPPER = ["runtime", "vm", "compiler", "builtins", "trir", "interpreter", "Interpreter"]
# The parser sits above the AST and `Value`, so naming it from below is upward
# too; from inside the parser it is not.
UPPER_UNLESS_PARSER = ["parser"]


def upper_re(in_parser: bool) -> re.Pattern[str]:
    names = UPPER + ([] if in_parser else UPPER_UNLESS_PARSER)
    return re.compile(r"\bcrate::(?:" + "|".join(names) + r")\b")


def count_masked(src: str, in_parser: bool) -> int:
    masked = _ps.blank_test_regions(_ps.mask_non_code(src))
    return len(upper_re(in_parser).findall(masked))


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
    counts: dict[str, int] = {}
    for path in lower_files():
        if path.resolve() in skip:
            continue
        in_parser = (SRC / "parser") in path.parents or (SRC / "rakuast") in path.parents
        n = count_masked(path.read_text(encoding="utf-8"), in_parser)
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
# Upward references (crate::runtime / vm / compiler / builtins / trir /
# Interpreter, and crate::parser from below the parser) from the lower layers
# (ast, parser, value, opcode, env, gc and the leaf modules), per file. See
# scripts/check-layer-deps.py and issue #10779. Format: <path> <count>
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
    snippet = """
use crate::runtime::{A, B};
use crate::value::Value;
fn f(i: &crate::Interpreter) { crate::builtins::x(); crate::parser::y(); }
// crate::vm::commented
fn s() -> &'static str { "crate::compiler::in_a_string" }
#[cfg(test)]
mod tests { use crate::runtime::T; }
"""
    below, inside = count_masked(snippet, False), count_masked(snippet, True)
    if (below, inside) != (4, 3):
        print(f"check-layer-deps: self-test expected (4, 3), got ({below}, {inside})",
              file=sys.stderr)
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
