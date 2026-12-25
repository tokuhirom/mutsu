#!/usr/bin/env python3
"""Ban on hand-rolled AST walkers (ADR-0137).

An analysis that asks a question about an AST subtree implements
`crate::ast_visit::Visit` and lets the exhaustive `walk_*` functions do the
recursion. A private recursive `match` over `Stmt`/`Expr` duplicates that
recursion, and its `_ =>` arm silently skips every variant it forgot -- or
that is added later. So a hand-rolled walker fails, unless a comment in the
block right above its `fn` line says why the visitor cannot express it:

    // ast-walkers: allow -- <reason>

    scripts/check-ast-walkers.py              # check
    scripts/check-ast-walkers.py --self-test

A "walker" here is a function that takes a `Stmt` or `Expr` (in any form:
`&Stmt`, `&[Stmt]`, `&mut Expr`, `Vec<Stmt>`, ...), matches on `Stmt::` /
`Expr::` variants in its body, and is recursive -- it calls itself, or is part
of a cycle of such functions in the same file. Code generation, a lowering
that builds a new tree, and recursion that follows one path (an lvalue chain,
a statement tail) match that shape too; they are what the comment is for. For
a question about a subtree, override the visitor's hooks first, and keep the
walk hand-rolled only when that cannot express it. An allow comment above a
function that is no walker fails as well, so a reason goes away with its walker.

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
# The parser crate (ADR-21905) is checked with the interpreter.
SRCS = [SRC, ROOT / "crates" / "mutsu-syntax" / "src", ROOT / "crates" / "mutsu-core" / "src", ROOT / "crates" / "mutsu-compiler" / "src"]
VISITOR_DIR = SRCS[1] / "ast_visit"

_spec = importlib.util.spec_from_file_location(
    "panic_surface", ROOT / "scripts" / "check-panic-surface.py"
)
assert _spec and _spec.loader
_ps = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_ps)
_ps.CFG_TEST_ATTR_RE = re.compile(r"#\[cfg\((?:test|all\(test\b[^\]]*\))\)\]")

FN_RE = re.compile(r"\bfn\s+([A-Za-z_][A-Za-z0-9_]*)\s*(?:<[^{;]*?>)?\s*\(")
AST_TYPE_RE = re.compile(r"\b(?:Stmt|Expr)\b")
ALLOW_RE = re.compile(r"^\s*// ast-walkers: allow\b(.*)$")
REASON_RE = re.compile(r"^ -- \S")
VARIANT_RE = re.compile(r"\b(?:Stmt|Expr)::[A-Z]")


def _matching(src: str, open_idx: int, open_ch: str, close_ch: str) -> int:
    depth = 0
    for i in range(open_idx, len(src)):
        c = src[i]
        if c == open_ch:
            depth += 1
        elif c == close_ch:
            depth -= 1
            if depth == 0:
                return i
    return len(src) - 1


def functions(src: str) -> list[tuple[int, str, str, str]]:
    """(offset, name, parameter list, body) of every `fn` with a body, nested ones too."""
    out = []
    for m in FN_RE.finditer(src):
        params_open = m.end() - 1
        params_close = _matching(src, params_open, "(", ")")
        brace = src.find("{", params_close)
        semi = src.find(";", params_close)
        if brace == -1 or (semi != -1 and semi < brace):
            continue  # a trait method signature without a body
        body_close = _matching(src, brace, "{", "}")
        out.append((m.start(), m.group(1), src[params_open : params_close + 1], src[brace : body_close + 1]))
    return out


def walkers(src: str) -> list[tuple[int, str]]:
    """(line index, name) of every recursive walker in masked source."""
    fns = [
        (at, name, body)
        for at, name, params, body in functions(src)
        if AST_TYPE_RE.search(params) and VARIANT_RE.search(body)
    ]
    names = {name for _, name, _ in fns}
    calls: dict[str, set[str]] = {}
    for _, name, body in fns:
        # Any reference counts: a call, a method call, or the function passed
        # by name (`.any(walk)`).
        called = {n for n in names if re.search(rf"(?<![A-Za-z0-9_]){re.escape(n)}(?![A-Za-z0-9_])", body)}
        calls.setdefault(name, set()).update(called)

    def reaches(start: str, goal: str) -> bool:
        seen, stack = set(), [start]
        while stack:
            cur = stack.pop()
            for nxt in calls.get(cur, ()):
                if nxt == goal:
                    return True
                if nxt not in seen:
                    seen.add(nxt)
                    stack.append(nxt)
        return False

    return [(src.count("\n", 0, at), name) for at, name, _ in fns if reaches(name, name)]


def check_source(src: str) -> list[tuple[int, str]]:
    """(1-based line, problem) for every violation in one file's text."""
    lines = src.split("\n")
    masked = _ps.blank_test_regions(_ps.mask_non_code(src))
    problems, used = [], set()
    for at, name in walkers(masked):
        allowed = False
        i = at - 1
        while i >= 0 and lines[i].lstrip().startswith(("//", "#[")):
            m = ALLOW_RE.match(lines[i])
            if m:
                used.add(i)
                allowed = True
                if not REASON_RE.match(m.group(1)):
                    problems.append((i + 1, f"the allow comment of `{name}` gives no reason"))
            i -= 1
        if not allowed:
            problems.append((at + 1, f"`{name}` is a hand-rolled recursive AST walker"))
    for i, line in enumerate(lines):
        if ALLOW_RE.match(line) and i not in used:
            problems.append((i + 1, "an allow comment that is not above a walker"))
    return sorted(problems)


def self_test() -> int:
    snippet = """\
fn direct(s: &Stmt) -> bool {
    match s { Stmt::Block(b) => b.iter().any(direct), _ => false }
}
fn even(e: &Expr) -> bool { match e { Expr::Grouped(i) => odd(i), _ => true } }
/// Doc.
// ast-walkers: allow -- a spine
#[inline]
fn odd(e: &Expr) -> bool { match e { Expr::Grouped(i) => even(i), _ => false } }
fn shallow(s: &Stmt) -> bool { matches!(s, Stmt::Block(_)) }
fn recursive_but_not_ast(n: u32) -> u32 { if n == 0 { 0 } else { recursive_but_not_ast(n - 1) } }
// fn commented(s: &Stmt) { match s { Stmt::Block(b) => commented(s) } }
fn visitor(v: &mut V, s: &Stmt) { walk_stmt(v, s) }
// ast-walkers: allow
fn no_reason(s: &Stmt) { match s { Stmt::Block(_) => no_reason(s), _ => {} } }
// ast-walkers: allow -- not needed
fn no_walker(s: &Stmt) {}
#[cfg(test)]
mod tests {
    fn in_test(s: &Stmt) { match s { Stmt::Block(_) => in_test(s), _ => {} } }
}
"""
    got = [line for line, _ in check_source(snippet)]
    if got != [1, 4, 13, 15]:
        print(f"check-ast-walkers: self-test expected lines 1, 4, 13, 15, got {got}", file=sys.stderr)
        return 1
    print("check-ast-walkers: self-test ok")
    return 0


def main(argv: list[str]) -> int:
    if "--self-test" in argv:
        return self_test()
    skip = _ps.test_only_module_files()
    failed = False
    for path in sorted(p for root in SRCS for p in root.rglob("*.rs")):
        if path.resolve() in skip or VISITOR_DIR in path.parents:
            continue
        for line, problem in check_source(path.read_text(encoding="utf-8")):
            failed = True
            print(f"check-ast-walkers: {path.relative_to(ROOT).as_posix()}:{line}: {problem}",
                  file=sys.stderr)
    if failed:
        print("\n" + __doc__.split("\n\n", 1)[1].split("\n\n    scripts/", 1)[0], file=sys.stderr)
        return 1
    print("check-ast-walkers: ok")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
