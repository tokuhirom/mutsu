#!/usr/bin/env python3
"""Copy the workspace to a directory the crates are packaged from.

The copy differs from the working tree in one way: the plain `//` comments of
the root crate `mutsu` are gone. They were a quarter of its archive, which
crates.io refuses over 10 MiB and `check-package-size.sh` over 9 MiB. The
repository keeps them, and so do doc comments (`///`, `//!`), which docs.rs
reads. Each comment leaves its line behind, so the line numbers of a panic or a
backtrace are the repository's.

`check-package-size.sh` measures archives of this copy and `publish-crates.sh`
uploads them, so what is measured is what is published.

Usage: scripts/stage-packages.py DEST | --self-test
"""
from __future__ import annotations

import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent

# What cargo reads to package the workspace: every member's manifest and
# targets, and the files their `include` lists name.
STAGED = [
    ".cargo", "Cargo.toml", "Cargo.lock", "LICENSE", "README.md", "build.rs",
    "crates", "examples", "src", "tests",
]

# The tokens a `//` can hide in, and comments. Tried in this order at each
# position; a lifetime (`'a`) matches none of them.
TOKEN = re.compile(
    r"""
      \b(?:br|cr|r)(?P<hashes>\#*)"(?:.|\n)*?"(?P=hashes)   # raw string
    | "(?:[^"\\]|\\(?:.|\n))*"                              # string
    | '(?:[^'\\\n]|\\(?:u\{[^}]*\}|x..|.))'                 # char
    | (?P<line>[ \t]*//[^\n]*)
    | (?P<block>/\*)
    """,
    re.X,
)
BLOCK_EDGE = re.compile(r"/\*|\*/")


# Cost: O(n), n = chars of the source.
def strip_line_comments(source: str) -> str:
    """`source` without its plain `//` comments; every line stays a line."""
    out = []
    pos = 0
    while m := TOKEN.search(source, pos):
        out.append(source[pos:m.start()])
        pos = m.end()
        if m["block"]:
            depth = 1
            while depth:
                edge = BLOCK_EDGE.search(source, pos)
                if edge is None:
                    raise ValueError("unterminated block comment")
                depth += 1 if edge[0] == "/*" else -1
                pos = edge.end()
        elif m["line"] is not None:
            text = m[0].lstrip(" \t")
            doc = text.startswith("//!") or (
                text.startswith("///") and not text.startswith("////")
            )
            if not doc:
                continue
        out.append(source[m.start():pos])
    out.append(source[pos:])
    return "".join(out)


def stage(dest: Path) -> None:
    # The files git knows or would add: not `target/`, and not what is ignored.
    names = subprocess.run(
        ["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard", "--", *STAGED],
        cwd=ROOT, check=True, capture_output=True,
    ).stdout.decode().split("\0")
    for name in sorted(set(filter(None, names))):
        source = ROOT / name
        if not source.exists():
            continue  # deleted, not committed yet
        target = dest / name
        target.parent.mkdir(parents=True, exist_ok=True)
        if source.is_dir():
            # A link to a directory: `crates/mutsu-core/bundled` is one, and
            # its files belong to the archive.
            shutil.copytree(source, target)
            continue
        if name.startswith("src/") and name.endswith(".rs"):
            text = source.read_text(encoding="utf-8")
            try:
                target.write_text(strip_line_comments(text), encoding="utf-8")
            except ValueError as e:
                sys.exit(f"stage-packages: {name}: {e}")
        else:
            shutil.copyfile(source, target)


def self_test() -> None:
    cases = {
        "a; // x\nb;\n": "a;\nb;\n",
        "    // x\n    b;\n": "\n    b;\n",
        "/// doc // more\n//! doc\n//// not doc\n": "/// doc // more\n//! doc\n\n",
        'let u = "http://x"; // y': 'let u = "http://x";',
        r'let q = "\"//"; // y': r'let q = "\"//";',
        'r#"a " // b\n// c"#; // y': 'r#"a " // b\n// c"#;',
        'br"//"; r"\\"; // y': 'br"//"; r"\\";',
        "'\"'; // y\n\"//\"": "'\"';\n\"//\"",
        r"'\''; b'\\'; // y": r"'\''; b'\\';",
        "fn f<'a>(x: &'a str) {} // it's": "fn f<'a>(x: &'a str) {}",
        "/* a /* // b */ // c */ d // e": "/* a /* // b */ // c */ d",
        '"a \\\n // b"; // c': '"a \\\n // b";',
    }
    for source, want in cases.items():
        got = strip_line_comments(source)
        if got != want:
            sys.exit(f"stage-packages self-test: {source!r}\n  gives {got!r}\n  not   {want!r}")
    print("stage-packages self-test: ok")


def main() -> None:
    if len(sys.argv) != 2:
        sys.exit(__doc__)
    if sys.argv[1] == "--self-test":
        self_test()
        return
    stage(Path(sys.argv[1]))


if __name__ == "__main__":
    main()
