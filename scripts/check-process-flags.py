#!/usr/bin/env python3
"""Ban on process-wide flags that switch a fast path off (ADR-23783 D1).

A flag such as "some routine was wrapped" or "a second thread exists" may let
code skip a check. It may not make a fast path decline: one `.wrap` in one
module then slows every call of the program. When the flag is set, the fast
path asks the object it is about to use (its class, its name, its cell, the
code being run) and declines for that object only.

The check finds every function that answers a process-wide flag (it returns
`bool` and loads a `static ...: Atomic...`), and every place in src/vm and
src/trir where a set flag alone decides against the fast path:

    if x || flag() { return None; }        // or `return false`, `Declined`
    if y && !flag() && let Some(v) = lane()

A flag used so needs a reason in the comment above its function or its static,
saying why no single object can be asked instead:

    // Process flag: <reason>

There is no count and no list to update: a new use of an unexplained flag
fails. Run by `make checks`.

    scripts/check-process-flags.py [--self-test | --list]
"""

import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
FAST_PATH_DIRS = ("src/vm/", "src/vm.rs", "src/trir/")
MARKER = "// Process flag: "

STATIC = re.compile(
    r"^[ \t]*(?:pub(?:\([^)]*\))? )?static ([A-Z][A-Z_0-9]*):\s*"
    r"(?:std::sync::atomic::)?Atomic(?:Bool|U8|U32|U64|Usize)\b",
    re.M,
)
PREDICATE = re.compile(r"\bfn (\w+)\s*\(([^)]*)\)\s*->\s*bool\s*\{([^{}]*)\}")
DECLINES = re.compile(
    r"\{\s*return (?:None|false|Ok\((?:None|false|\w*(?:::)?\w*Declined)\))\s*;"
)


def without_comments(text):
    """`text` with every `//` comment blanked, offsets unchanged."""
    return re.sub(r"//[^\n]*", lambda m: " " * len(m.group()), text)


def comment_above(text, offset):
    """The comment and attribute lines right above the line at `offset`."""
    lines = text[: text.rfind("\n", 0, offset) + 1].splitlines()
    above = []
    while lines and re.match(r"\s*(//|#\[)", lines[-1]):
        above.append(lines.pop())
    return "\n".join(reversed(above))


def flag_predicates(sources):
    """`{function: explained?}` of the functions that answer a flag. A method
    is keyed `.name`, any other function `name`: `set.any()` is no call of a
    free `any()`."""
    code = {path: without_comments(text) for path, text in sources.items()}
    statics = {}
    for path, text in code.items():
        for m in STATIC.finditer(text):
            note = comment_above(sources[path], m.start(1))
            statics.setdefault((path, m.group(1)), note)
    names = {name for _, name in statics}
    predicates = {}
    for path, text in code.items():
        for m in PREDICATE.finditer(text):
            body = m.group(3)
            if ".load(" not in body:
                continue
            read = [n for n in re.findall(r"\b[A-Z][A-Z_0-9]*\b", body) if n in names]
            if not read:
                continue
            notes = comment_above(sources[path], m.start()) + "".join(
                note for (_, name), note in statics.items() if name in read
            )
            explained = bool(re.search(re.escape(MARKER) + r"\S", notes))
            key = ("." if re.search(r"\bself\b", m.group(2)) else "") + m.group(1)
            predicates[key] = predicates.get(key, True) and explained
    return predicates


def condition_end(text, start):
    """The offset of the `{` that opens the block of the condition around
    `start`, or None when the expression ends first."""
    depth = 0
    for i in range(start, min(len(text), start + 4000)):
        c = text[i]
        if c in "([":
            depth += 1
        elif c in ")]":
            depth -= 1
        elif c == "{" and depth <= 0:
            return i
        elif c == ";" and depth <= 0:
            return None
    return None


def declining_uses(text, predicates):
    """`(line, function)` of each place where a set flag alone declines."""
    code = without_comments(text)
    found = []
    names = {key.lstrip(".") for key in predicates}
    call = re.compile(
        r"(!\s*)?(?:\b\w+(?:\(\))?\s*(?:::|\.)\s*)*\b(" + "|".join(sorted(names)) + r")\(\)"
    )
    for m in call.finditer(code):
        key = m.group(2)
        if code[: m.start(2)].rstrip().endswith("."):
            key = "." + key
        if key not in predicates:
            continue
        before = code[: m.start()].rstrip()
        after = code[m.end() :].lstrip()
        brace = condition_end(code, m.end())
        returns = bool(brace is not None and DECLINES.match(code, brace))
        if m.group(1):
            # `if !a() && !b() { return None; }` leaves when nothing is set.
            declines = not returns and (before.endswith("&&") or after.startswith("&&"))
        else:
            alone = before.endswith("||") or re.search(r"\bif$", before)
            declines = alone and not after.startswith("&&") and returns
        if declines:
            found.append((code.count("\n", 0, m.start()) + 1, key))
    return found


def self_test():
    flags = {
        "flags.rs": "static A: AtomicBool = X;\nfn a() -> bool { A.load(R) }\n"
        "// Process flag: an operator has no cell.\n"
        "static B: AtomicBool = X;\nfn b() -> bool { B.load(R) }\n"
        "static C: AtomicBool = X;\nfn c(&self) -> bool { C.load(R) }\n"
    }
    predicates = flag_predicates(flags)
    assert predicates == {"a": False, "b": True, ".c": False}, predicates
    cases = [
        ("if x || m::a() { return None; }", 1),
        ("if m::a() { return Ok(LoopOutcome::Declined); }", 1),
        ("if x || self.types.c() { return None; }", 1),
        ("if x && !a() && let Some(v) = lane() { v }", 1),
        ("if a() && self.asks(v) { return None; }", 0),
        ("if x || (a() && self.asks(v)) { return None; }", 0),
        ("if !a() { return None; }", 0),
        ("if !a() && !a() { return None; }", 0),
        ("if a() { self.take_lock(); }", 0),
        ("// if a() { return None; }", 0),
        ("if self.set.a() { return None; }", 0),
        ("if (!a() || self.asks(v)) && y { v }", 0),
    ]
    for text, want in cases:
        got = len(declining_uses(text, predicates))
        assert got == want, (text, got, want)
    print("check-process-flags self-test: ok")


def main(argv):
    if argv == ["--self-test"]:
        self_test()
        return 0
    listed = subprocess.run(
        ["git", "ls-files", "--cached", "--others", "--exclude-standard", "src", "crates"],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout.splitlines()
    sources = {
        path: (ROOT / path).read_text()
        for path in listed
        if path.endswith(".rs") and "test" not in Path(path).name and (ROOT / path).exists()
    }
    predicates = flag_predicates(sources)
    failed = 0
    for path, text in sorted(sources.items()):
        if not path.startswith(FAST_PATH_DIRS):
            continue
        for line, name in declining_uses(text, predicates):
            if argv == ["--list"]:
                print(f"{path}:{line}: {name}{'' if predicates[name] else ' (no reason)'}")
            elif not predicates[name]:
                failed += 1
                print(f"{path}:{line}: `{name.lstrip('.')}()` alone switches this fast path off", file=sys.stderr)
    if failed:
        print(
            "check-process-flags FAILED: ask the object the fast path is about to use, not the\n"
            "process (docs/adr/23783-a-fast-path-asks-the-object-not-the-process.md, D1). If the\n"
            f"fact has no owner to ask, say why above the flag: `{MARKER}<reason>`.",
            file=sys.stderr,
        )
        return 1
    if not argv:
        print("check-process-flags: ok")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
