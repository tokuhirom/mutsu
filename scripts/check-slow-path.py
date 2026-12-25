#!/usr/bin/env python3
"""Ban on slow-path / tree-walk fallbacks (#11510).

A feature is implemented in the compiler and the VM; nothing falls back to
walking the AST or to the runtime's by-name method dispatcher (AGENTS.md, Hard
rules). One site of any of these kinds fails the check:

  todo   a `TODO: compile to bytecode` comment -- the label the fallbacks used
         to carry. There is no sanctioned temporary slow path any more: add the
         bytecode instead.
  vm     a `call_method_with_values(` call under src/vm/ -- the VM bridging
         back into the runtime's by-name dispatcher instead of dispatching
         through a compiled row, shape or call-site lane.
  vmw    a `vm_call_method_with_values(` call under src/vm/ -- the same bridge
         through the VM's wrapper (which only routes a callable receiver
         first).

The only exceptions are the two sites in CARRIERS below, both recorded in
docs/vm-interpreter-fallback-ledger.md section C. Do not add to that list to make a change pass.

    scripts/check-slow-path.py
    scripts/check-slow-path.py --self-test

The dynamic counterpart is scripts/slow-path-survey.sh: the number of distinct
`Class.method` shapes that still reach `run_instance_method` over `t/` and the
roast whitelist.

Comments and string literals are masked for the call-site kinds (the `todo`
kind reads comments on purpose), and `#[cfg(test)]` items are blanked, the way
scripts/check-interp-construction.py does it.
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

# Reflection, which has no bytecode form.
CARRIERS = {
    # Pseudo-methods (`.WHY`, `.WHICH`).
    ("vm", "src/vm/vm_call_method_compiled_interpret.rs"): 1,
    # The compiled resolver's generic tail (maintainer decision, #20195).
    ("vmw", "src/vm/vm_call_method_compiled_interpret.rs"): 1,
}

KINDS = {
    "todo": "`TODO: compile to bytecode` marker(s)",
    "vm": "`call_method_with_values(` call(s) in src/vm/",
    "vmw": "`vm_call_method_with_values(` call(s) in src/vm/",
}

_spec = importlib.util.spec_from_file_location(
    "panic_surface", ROOT / "scripts" / "check-panic-surface.py"
)
assert _spec and _spec.loader
_ps = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_ps)
_ps.CFG_TEST_ATTR_RE = re.compile(r"#\[cfg\((?:test|all\(test\b[^\]]*\))\)\]")

TODO_RE = re.compile(r"TODO:\s*compile to bytecode")
# `vm_call_method_with_values(` and friends are other functions: the name must
# not continue an identifier on the left.
CALL_RE = re.compile(r"(?<![A-Za-z0-9_])call_method_with_values\s*\(")
# The VM's wrapper around it; its own `fn` definition is not a call site.
WRAPPER_RE = re.compile(r"(?<![A-Za-z0-9_])(?<!fn )vm_call_method_with_values\s*\(")

def count_todo(src: str) -> int:
    return len(TODO_RE.findall(_ps.blank_test_regions(src)))


def count_vm_calls(src: str) -> int:
    return len(CALL_RE.findall(_ps.blank_test_regions(_ps.mask_non_code(src))))


def count_vm_wrapper_calls(src: str) -> int:
    return len(WRAPPER_RE.findall(_ps.blank_test_regions(_ps.mask_non_code(src))))


def current_counts() -> dict[tuple[str, str], int]:
    skip = _ps.test_only_module_files()
    counts: dict[tuple[str, str], int] = {}
    for path in sorted(p for root in SRCS for p in root.rglob("*.rs")):
        if path.resolve() in skip:
            continue
        rel = path.relative_to(ROOT).as_posix()
        text = path.read_text(encoding="utf-8")
        n = count_todo(text)
        if n:
            counts[("todo", rel)] = n
        if rel.startswith("src/vm/"):
            n = count_vm_calls(text)
            if n:
                counts[("vm", rel)] = n
            n = count_vm_wrapper_calls(text)
            if n:
                counts[("vmw", rel)] = n
    return counts


def violations(counts: dict[tuple[str, str], int]) -> list[str]:
    out = []
    for kind, path in sorted(counts.keys() | CARRIERS.keys()):
        n, allowed = counts.get((kind, path), 0), CARRIERS.get((kind, path), 0)
        if n > allowed:
            except_for = f", {allowed} of them the recorded carrier" if allowed else ""
            out.append(f"{path}: {n} {KINDS[kind]}{except_for}")
        elif n < allowed:
            out.append(f"{path}: the carrier `{kind}` is gone; delete its row from CARRIERS")
    return out


def self_test() -> int:
    todo = """
// TODO: compile to bytecode
fn a() {} // TODO:  compile to bytecode, later
/// not a marker: TODO compile
#[cfg(test)]
mod tests {
    // TODO: compile to bytecode
}
"""
    got = count_todo(todo)
    if got != 2:
        print(f"check-slow-path: self-test (todo) expected 2, got {got}", file=sys.stderr)
        return 1
    calls = """
fn a(&mut self) { self.call_method_with_values(t, "x", vec![]); }
fn b(&mut self) { let r = i.call_method_with_values (t, "y", args)?; }
fn c(&mut self) { self.vm_call_method_with_values(t, "z", args); }
fn d(&mut self) { self.try_call_method_with_values(t, "z", args); }
// self.call_method_with_values(t, "comment", vec![]);
fn e() { let s = "call_method_with_values("; }
#[cfg(test)]
mod tests {
    fn f(&mut self) { self.call_method_with_values(t, "t", vec![]); }
}
"""
    got = count_vm_calls(calls)
    if got != 2:
        print(f"check-slow-path: self-test (vm) expected 2, got {got}", file=sys.stderr)
        return 1
    wrapper = calls + """
pub(crate) fn vm_call_method_with_values(&mut self, t: Value) -> R { todo!() }
fn g(&mut self) { self.my_vm_call_method_with_values(t, "w", args); }
"""
    got = count_vm_wrapper_calls(wrapper)
    if got != 1:
        print(f"check-slow-path: self-test (vmw) expected 1, got {got}", file=sys.stderr)
        return 1
    row = ("vmw", "src/vm/vm_call_method_compiled_interpret.rs")
    cases = [
        (dict(CARRIERS), 0),
        ({**CARRIERS, ("todo", "src/a.rs"): 1}, 1),
        ({**CARRIERS, ("vm", "src/vm/a.rs"): 1}, 1),
        ({**CARRIERS, row: 2}, 1),
        ({k: n for k, n in CARRIERS.items() if k != row}, 1),
    ]
    for counts, expected in cases:
        got = len(violations(counts))
        if got != expected:
            print(f"check-slow-path: self-test (ban) expected {expected}, got {got}: {counts}",
                  file=sys.stderr)
            return 1
    print("check-slow-path: self-test ok")
    return 0


def main(argv: list[str]) -> int:
    if "--self-test" in argv:
        return self_test()
    found = violations(current_counts())
    for line in found:
        print(f"check-slow-path: {line}", file=sys.stderr)
    if found:
        print("\n  Implement the feature in the compiler and the VM instead of adding a slow path"
              " (AGENTS.md, Hard rules).", file=sys.stderr)
        return 1
    print(f"check-slow-path: no slow path beyond the {len(CARRIERS)} recorded carriers")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
