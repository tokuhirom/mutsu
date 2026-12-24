#!/usr/bin/env python3
"""Only the compiler's resolver builds an instruction that looks a name up (ADR-23781 D2).

    scripts/check-by-name-ops.py              fail on a construction site elsewhere
    scripts/check-by-name-ops.py --self-test  check the patterns first

An instruction such as `GetGlobal` carries a `ByNameReason`, the reason why the
compiler could not give a place. `compiler/resolve.rs` is the one module that
picks reasons. Everywhere else such an instruction may only be matched, with the
reason ignored:

    OpCode::GetGlobal(name_idx, _)          a pattern: fine
    OpCode::GetGlobal(name_idx, reason)     refused: a construction, or a
                                            pattern that could feed one

Emit through a `Compiler::emit_*_by_name` function of `resolve.rs` instead. A
use that fits none of them needs a new function there, with its reason.
"""
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
ALLOWED = {
    "crates/mutsu-compiler/src/compiler/resolve.rs",
    "crates/mutsu-core/src/opcode/by_name_reason.rs",
}
# The enum's own field types, and its re-export.
OPCODE = "crates/mutsu-core/src/opcode.rs"

TUPLE = re.compile(
    r"\bOpCode::(GetGlobal|GetGlobalDeferred|SetGlobal|GetBareWord|GetBareWordOverScalar)"
    r"\(([^()]*)\)"
)
STRUCT = re.compile(r"\bOpCode::(SetGlobalRaw)\s*\{([^{}]*)\}")
COMMENT = re.compile(r"//[^\n]*")


def sites(text, is_opcode):
    """`(line, code)` of every refused use in `text`."""
    # Keep the offsets: a comment becomes blanks.
    code = COMMENT.sub(lambda m: " " * len(m[0]), text)
    found = []
    for m in TUPLE.finditer(code):
        args = [a.strip() for a in m[2].split(",") if a.strip()]
        if args != [".."] and args[1:] != ["_"]:
            found.append(m.start())
    for m in STRUCT.finditer(code):
        fields = [a.strip() for a in m[2].split(",") if a.strip()]
        if ".." not in fields or any(f.startswith("reason") for f in fields):
            found.append(m.start())
    if not is_opcode:
        found += [m.start() for m in re.finditer(r"\bByNameReason\b", code)]
    return [
        (code.count("\n", 0, at) + 1, code[at:].split("\n", 1)[0].strip())
        for at in sorted(set(found))
    ]


def self_test():
    refused = [
        "self.code.emit(OpCode::GetGlobal(idx, reason));",
        "self.code.emit(OpCode::SetGlobal(\n    idx,\n    ByNameReason::Temporary,\n));",
        "OpCode::GetBareWord(idx, _reason) => {}",
        "OpCode::SetGlobalRaw { name_idx, constant: true, reason }",
        "use crate::opcode::ByNameReason;",
    ]
    fine = [
        "OpCode::GetGlobal(..) => {}",
        "OpCode::GetGlobal(idx, _) | OpCode::GetGlobalDeferred(idx, _) => {}",
        "OpCode::SetGlobalRaw { name_idx: idx, .. } => {}",
        "// OpCode::GetGlobal(idx, reason)",
        "self.emit_read_by_name(idx);",
    ]
    for snippet in refused:
        assert sites(snippet, False), f"not refused: {snippet}"
    for snippet in fine:
        assert not sites(snippet, False), f"refused: {snippet}"
    print("check-by-name-ops self-test: ok")


def main():
    if "--self-test" in sys.argv[1:]:
        self_test()
        return 0
    bad = []
    for top in ("crates", "src"):
        for path in sorted((ROOT / top).rglob("*.rs")):
            name = path.relative_to(ROOT).as_posix()
            if name in ALLOWED:
                continue
            for line, code in sites(path.read_text(), name == OPCODE):
                bad.append(f"{name}:{line}: {code}")
    if bad:
        print("\n".join(bad))
        print(
            "\nOnly compiler/resolve.rs may build an instruction that looks a name up "
            "(ADR-23781 D2). See scripts/check-by-name-ops.py.",
            file=sys.stderr,
        )
        return 1
    print("check-by-name-ops: ok")
    return 0


if __name__ == "__main__":
    sys.exit(main())
