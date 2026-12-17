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

A second boundary (ADR-21905 D7) guards the split of the tokenizer, parser and
RakuAST frontend into `crates/mutsu-syntax`: the modules listed in SYNTAX are
the ones that move, and every `crate::<module>` path from a SYNTAX file to a
module outside SYNTAX (or to one of lib.rs's re-exports of such a module, like
`crate::Value`) counts once. Those counts live in
scripts/syntax-boundary-baseline.txt and follow the same rule: they may go down,
never up, and `--update` re-cuts both baselines. The physical move happens when
that baseline is empty.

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


# The top-level modules that move to `crates/mutsu-syntax` (ADR-21905 D1): the
# AST, the parser, the RakuAST frontend and the leaf tables they read. A module
# joins this list when the split decides it moves; removing one needs the ADR.
# The RakuAST object model (ADR-21905 D5) is still inside `rakuast`; it is cut
# out by its own slice, which narrows this list to files.
SYNTAX = [
    "ast", "ast_visit", "parser", "rakuast", "token_kind", "symbol", "op_prec",
    "regex_tree", "regex_code_nested", "regex_named_lookup", "regex_qq_atoms",
    "regex_source_scan", "qualified", "meta_ns", "scope", "source_comments",
    "source_excerpt", "unit_source_text", "decl_doc", "trace", "ucd",
    "grapheme_break", "grapheme_break_data", "raku_text", "grapheme_index", "codepoint", "str_scan",
    "static_str_set", "term_names", "anon_names", "adverb_name", "type_smiley",
    "type_captures", "known_types", "known_compound_types", "native_types",
    "c_types", "core_type_names", "core_infix_names", "builtin_functions",
    "builtin_enum_consts", "signal_table", "op_names", "lvalue_call",
    "whatever_curry", "with_desugar", "chain_compare", "placeholder_order",
    "predicate_shape", "param_destructure", "parse_dispatch", "var_trait_lift",
    "module_display_files", "word_wrap", "numeral_text",
    # The parse-time execution seams; they become the `ParseHost` trait
    # (ADR-21905 D6), which the syntax crate defines.
    "compile_time_loader", "slang_link", "slang_replay",
    # Env-key spelling classifiers, moved below `env` (ADR-21905 slice 2).
    "env_key_names",
    # The packed string tables the Unicode name tables are built from.
    "packed_strs",
    # The parse-time temp-name counter, and the native stack guard the parser
    # recurses under (ADR-21905 D9 has the crate provide it).
    "compile_session", "native_stack", "stack_budget",
    # The thread's current unit file and the EVAL unit counter.
    "unit_source_file",
    # The runtime services the parser calls (ADR-21905 D6).
    "parse_hooks", "symbol_serde", "alias_key_log", "cache_files", "scan_cache",
    "bundle_paths", "type_id", "builtin_types",
]
# lib.rs re-exports of modules outside SYNTAX, reachable as `crate::<Name>`.
OUTSIDE_REEXPORTS = [
    "Interpreter", "Entry", "Value", "HashKey", "RuntimeError", "RuntimeErrorCode",
    "translate_nl_in", "ProfileCliOptions",
]
SYNTAX_BASELINE = ROOT / "scripts" / "syntax-boundary-baseline.txt"


def top_level_modules() -> list[str]:
    names = set()
    for p in SRC.iterdir():
        if p.is_dir() and any(p.rglob("*.rs")):
            names.add(p.name)
        elif p.suffix == ".rs" and p.stem not in ("lib", "main"):
            names.add(p.stem)
    return sorted(names)


def outside_re(modules: list[str]) -> re.Pattern[str]:
    outside = [m for m in modules if m not in SYNTAX] + OUTSIDE_REEXPORTS
    return re.compile(r"\bcrate::(?:" + "|".join(sorted(outside)) + r")\b")


def syntax_files() -> list[Path]:
    out: list[Path] = []
    for name in SYNTAX:
        d, f = SRC / name, SRC / f"{name}.rs"
        if d.is_dir():
            out.extend(sorted(d.rglob("*.rs")))
        if f.is_file():
            out.append(f)
    return out


def syntax_counts() -> dict[str, int]:
    skip = _ps.test_only_module_files()
    pat = outside_re(top_level_modules())
    counts: dict[str, int] = {}
    for path in syntax_files():
        if path.resolve() in skip:
            continue
        masked = _ps.blank_test_regions(_ps.mask_non_code(path.read_text(encoding="utf-8")))
        n = len(pat.findall(masked))
        if n:
            counts[path.relative_to(ROOT).as_posix()] = n
    return counts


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


SYNTAX_HEADER = """\
# References from the files that move to crates/mutsu-syntax (SYNTAX in
# scripts/check-layer-deps.py) to modules that stay in the interpreter, per
# file (ADR-21905 D7). Format: <path> <count>
# Counts may only go down; the crate split happens when this list is empty.
# Re-cut with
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
    pat = outside_re(["ast", "parser", "value", "runtime", "symbol", "gc"])
    syn = """
use crate::value::{Value, ValueView};
use crate::symbol::Symbol;
fn f(e: crate::Value) { crate::gc::Gc::new(1); crate::ast::x(); crate::sym!(a); }
// crate::runtime::commented
"""
    n = len(pat.findall(_ps.blank_test_regions(_ps.mask_non_code(syn))))
    if n != 3:
        print(f"check-layer-deps: syntax self-test expected 3, got {n}", file=sys.stderr)
        return 1
    print("check-layer-deps: self-test ok")
    return 0


def main(argv: list[str]) -> int:
    if "--self-test" in argv:
        return self_test()
    boundaries = [
        ("upward", current_counts(), BASELINE, HEADER),
        ("syntax-boundary", syntax_counts(), SYNTAX_BASELINE, SYNTAX_HEADER),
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
