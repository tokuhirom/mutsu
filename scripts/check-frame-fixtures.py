#!/usr/bin/env python3
"""Ban on `Env` reads and writes of the fixed frame names (ADR-14843).

A method frame's `self`, `?CLASS` and `?ROLE` live in its `FrameFixtures`
record (`routine_stack`), and a closure carries its creator's record
(`SubData::fixtures`). No `Env` key stores them: a reader asks the record
(`frame_invocant`, `frame_fixture_value`), and a by-name store of `self`
reaches the record (`store_invocant_by_name`). This script keeps it that way.

It fails on every call of a method of an environment (`env`, `self.env()`,
`env_mut()`, `restored_env`, an `overlay`, ...) whose first argument spells one
of the three names: the string literals `"self"` / `"?CLASS"` / `"?ROLE"` or the
well-known symbols `wk::self_()`, `wk::class_decl()`, `wk::role_decl()`,
converted or not. A test of a name (`name == "self"`) is no access and is not
looked at, nor are comments and `#[cfg(test)]` code.

    scripts/check-frame-fixtures.py              # check
    scripts/check-frame-fixtures.py --self-test

This started as a ratchet over the number of times each file spelled the
names. An access that is right gives its reason on the line above it:

    // frame-fixtures: allow -- <reason>

Out of its reach: a key held in a variable (`env.insert(name, ..)`). The parser,
AST, compiler and RakuAST layers are out of scope: they spell the names as
source-level syntax, not as `Env` keys.

A plain routine's own `$self` parameter (ADR-0061) is the reserved `LEX_SELF`
(`$self`) lexical, not the `self` term (#15464).
"""
from __future__ import annotations

import importlib.util
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SRC = ROOT / "src"
# `Value`, `Env` and the GC live in `crates/mutsu-core` (ADR-22524).
SRCS = (SRC, ROOT / "crates" / "mutsu-core" / "src", ROOT / "crates" / "mutsu-compiler" / "src")
LAYERS = ("runtime", "vm", "builtins", "value", "gc", "jit")
ROOT_FILES = ("env.rs", "symbol.rs", "interpreter.rs")

_spec = importlib.util.spec_from_file_location(
    "panic_surface", ROOT / "scripts" / "check-panic-surface.py"
)
assert _spec and _spec.loader
_ps = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_ps)
_ps.CFG_TEST_ATTR_RE = re.compile(r"#\[cfg\((?:test|all\(test\b[^\]]*\))\)\]")

# An environment as the receiver, a method, and one of the names as the first
# argument, bare or inside a conversion (`Symbol::intern(..)`, `&..`,
# `String::from(..)`). Whitespace is free, so a call rustfmt broke is found too.
ACCESS_RE = re.compile(
    r"\b\w*(?:env|overlay)\w*\s*(?:\(\s*\)\s*)?\.\s*(?P<method>\w+)\s*\(\s*"
    r"&?\s*(?:(?:\w+::)*\w+!?\s*\(\s*&?\s*)?"
    r"(?:\"(?:self|\?CLASS|\?ROLE)\""
    r"|(?:\w+::)*wk::(?:self_|class_decl|role_decl)\s*\(\s*\))"
)
ALLOW_RE = re.compile(r"//\s*frame-fixtures: allow -- \S")


def strip_line_comment(line: str) -> str:
    """Cut a `//` comment, ignoring a `//` inside a string literal."""
    in_str = False
    i = 0
    while i < len(line):
        c = line[i]
        if in_str:
            if c == "\\":
                i += 1
            elif c == '"':
                in_str = False
        elif c == '"':
            in_str = True
        elif c == "/" and line.startswith("//", i):
            return line[:i]
        i += 1
    return line


def accesses(src: str) -> list[tuple[int, str]]:
    """The banned accesses of `src`, as (line number, line)."""
    masked = _ps.mask_non_code(src)
    blanked = _ps.blank_test_regions(masked)
    lines = src.splitlines()
    code = [
        # A line of code inside a `#[cfg(test)]` region is blanked.
        "" if m_line.strip() and not b_line.strip() else strip_line_comment(line)
        for line, m_line, b_line in zip(
            lines, masked.splitlines(), blanked.splitlines()
        )
    ]
    text = "\n".join(code)
    found = []
    for match in ACCESS_RE.finditer(text):
        # The line of the method name: a broken call chain starts above it.
        at = text.count("\n", 0, match.start("method"))
        if at == 0 or not ALLOW_RE.search(lines[at - 1]):
            found.append((at + 1, lines[at].strip()))
    return found


def scanned_files() -> list[Path]:
    files: list[Path] = [
        root / name for root in SRCS for name in ROOT_FILES if (root / name).exists()
    ]
    for root in SRCS:
        for layer in LAYERS:
            base = root / layer
            if base.is_dir():
                files.extend(sorted(base.rglob("*.rs")))
    return files


def check() -> int:
    skip = _ps.test_only_module_files()
    bad = [
        f"  {path.relative_to(ROOT).as_posix()}:{line}: {text}"
        for path in scanned_files()
        if path.resolve() not in skip
        for line, text in accesses(path.read_text(encoding="utf-8"))
    ]
    if bad:
        print("check-frame-fixtures: `Env` access under a fixed frame name:")
        print("\n".join(bad))
        print(
            "Read `self`/`?CLASS`/`?ROLE` from the frame record (frame_invocant,\n"
            "frame_fixture_value) and store through store_invocant_by_name; an Env\n"
            "key for them is what ADR-14843 retired. If this access is right, say why\n"
            "on the line above it: // frame-fixtures: allow -- <reason>"
        )
        return 1
    print("check-frame-fixtures: ok (no `Env` access under a fixed frame name)")
    return 0


def self_test() -> int:
    cases = [
        ('fn f() { env.get("self"); }', 1),
        ('fn f() { self.env().get("?CLASS"); self.env_mut().remove("?ROLE"); }', 2),
        ('fn f() { self.env.insert("self".to_string(), v); }', 1),
        ('fn f() { saved_env.insert(String::from("self"), v); }', 1),
        ("fn f() { self.env.remove_sym(crate::symbol::wk::self_()); }", 1),
        ('fn f() { env.get_sym(Symbol::intern("self")); }', 1),
        ('fn f() { env.get_sym(crate::sym!("self")); }', 1),
        ('fn f() {\n    self\n        .env()\n        .get(\n            "self",\n        );\n}', 1),
        ("fn f() { closed.overlay.get(&wk::class_decl()); }", 1),
        # A name test is no access.
        ('fn f() { name == "self" || matches!(name, "?CLASS" | "?ROLE") }', 0),
        ("fn f() { x == wk::self_() || y == wk::class_decl() }", 0),
        ('fn f() { env.iter().any(|(k, _)| k == "self") }', 0),
        # Neither is a container that is no environment.
        ('fn f() { local_map.get("self"); }', 0),
        ('fn f() { env.insert(name, "self"); }', 0),
        ('fn f() { env.get("selfish"); }', 0),
        ('// env.get("self")\nfn f() {}', 0),
        ('#[cfg(test)]\nmod t {\n    fn f() { env.get("self"); }\n}\n', 0),
        ('// frame-fixtures: allow -- the binder left it\nenv.remove("self");', 0),
        ('// frame-fixtures: allow --\nenv.remove("self");', 1),
    ]
    failed = 0
    for src, want in cases:
        got = len(accesses(src))
        if got != want:
            print(f"self-test FAILED: {src!r}: got {got}, want {want}")
            failed += 1
    if failed:
        return 1
    print("check-frame-fixtures: self-test ok")
    return 0


def main(argv: list[str]) -> int:
    if "--self-test" in argv:
        return self_test()
    return check()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
