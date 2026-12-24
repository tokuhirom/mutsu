#!/usr/bin/env python3
"""Compare the RakuAST method tables of two Rakudo releases (#23484).

The input is `crates/mutsu-core/src/rakudo_data/rakudo_method_tables.txt`, the
snapshot scripts/gen-rakudo-method-tables.raku writes. Run this at every Rakudo
baseline bump, after regenerating that file and before committing it:

    scripts/rakuast-method-drift.py                    # HEAD's table -> the working tree's
    scripts/rakuast-method-drift.py --old v2.0.0       # another git revision's table
    scripts/rakuast-method-drift.py --old A.txt --new B.txt
    scripts/rakuast-method-drift.py --rows-from F      # reuse a saved row dump, no cargo run

Per `RakuAST::*` class it prints the methods the class itself declares that were
added and removed, without Rakudo's internal `IMPL-*` ones. Two refinements:

  * a method the class no longer declares but still answers (`.^methods` lists
    it) has moved to a parent class or role, and is reported as moved;
  * a removed and an added method whose names are alike (`set-foo` and
    `replace-foo`, `foo` and `is-foo`) are reported as a probable rename.

Each removed, moved or renamed method says whether mutsu has a row for it on that class.
The last section lists the methods mutsu has a RakuAST row for that Rakudo does not
have, whichever release dropped them. That list should not grow. The table omits some
classes and roles mutsu has rows for (`RakuAST::Doc::Block`, `RakuAST::Type`), so those
are looked up in a running Rakudo: `--raku`, by default the `raku` on PATH, which has to
be the release the new table is from.

The rows are the dump `scripts/method-rows-report.py --dump-rows` prints.

This is a report, not a gate: it exits 0 whatever it finds.
"""

import argparse
import collections
import difflib
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent
TABLE = "crates/mutsu-core/src/rakudo_data/rakudo_method_tables.txt"
# Prefixes the 6.e cleanup may add, drop or exchange without changing what a method means.
AFFIXES = ("set-", "replace-", "add-", "get-", "is-", "has-", "to-")


# Asked per class with the type written out: some nested RakuAST packages have a raw NQP
# stash that a dynamic `::($name)` cannot read.
PROBE = r"""
use nqp;
say "RELEASE\t{$*RAKU.compiler.version}";
for $*IN.lines {
    my ($owner, @names) = .split("\t");
    my $type := try EVAL $owner;
    if $! { say "NOCLASS\t$owner"; next }
    # Asking a role whether it can do something puns it, which one with required
    # methods refuses, so a role's own method table and those of its roles are read.
    my $is-role = $type.HOW ~~ Metamodel::ParametricRoleHOW;
    my %has;
    if $is-role {
        %has{.^method_table.keys} = True xx * for $type.^roles;
        %has{$type.^method_table.keys} = True xx *;
    }
    for @names -> $name {
        say "NOMETHOD\t$owner\t$name"
            unless $is-role ?? (%has{$name}:exists) !! nqp::can(nqp::decont($type), $name);
    }
}
"""


def is_public(name):
    return not name.startswith("IMPL-")


def parse_table(text):
    """`(release, {owner: {"declared": names, "methods": names}})` for the RakuAST owners.

    The `.e` lines, what language revision 6.e adds, count as part of the list they extend."""
    release = "?"
    owners = collections.defaultdict(lambda: {"declared": set(), "methods": set()})
    for line in text.splitlines():
        if line.startswith("#"):
            if " on rakudo " in line:
                release = line.rsplit(" ", 1)[1]
            continue
        kind, owner, *names = line.split("\t")
        kind = kind.removesuffix(".e")
        if owner.startswith("RakuAST::") and kind in ("declared", "methods"):
            owners[owner][kind].update(name for name in names if name and is_public(name))
    return release, dict(owners)


def read_table(source):
    """The table at `source`: a file, or a git revision that has one."""
    if Path(source).is_file():
        return parse_table(Path(source).read_text(encoding="utf-8"))
    run = subprocess.run(
        ["git", "show", f"{source}:{TABLE}"], cwd=ROOT, capture_output=True, text=True
    )
    if run.returncode != 0:
        sys.exit(f"{source} is neither a file nor a revision with {TABLE}:\n{run.stderr}")
    return parse_table(run.stdout)


def parse_rows(text):
    """The `(owner, method)` pairs mutsu has a RakuAST row for."""
    rows = set()
    for line in text.splitlines():
        fields = line.split("\t")
        if fields[0] == "ROW" and len(fields) >= 7 and fields[1].startswith("RakuAST::"):
            rows.add((fields[1], fields[2]))
    return rows


def read_rows(path):
    if path:
        text = Path(path).read_text(encoding="utf-8")
    else:
        command = [sys.executable, str(ROOT / "scripts/method-rows-report.py"), "--dump-rows"]
        run = subprocess.run(command, cwd=ROOT, stdout=subprocess.PIPE, text=True)
        if run.returncode != 0:
            sys.exit("could not dump mutsu's method rows")
        text = run.stdout
    rows = parse_rows(text)
    if not rows:
        sys.exit("the row dump has no RakuAST rows")
    return rows


def stem(name):
    for affix in AFFIXES:
        if name.startswith(affix):
            return name[len(affix):]
    return name


def likeness(old, new):
    """How alike two method names are, 0..1; 1 when they differ in a known prefix only."""
    if stem(old) == stem(new):
        return 1.0
    return difflib.SequenceMatcher(None, stem(old), stem(new)).ratio()


def pair_renames(removed, added, threshold=0.6):
    """Match removed names with added ones, best match first, each name used once."""
    candidates = sorted(
        ((likeness(old, new), old, new) for old in removed for new in added),
        key=lambda item: (-item[0], item[1], item[2]),
    )
    renames = {}
    for score, old, new in candidates:
        if score >= threshold and old not in renames and new not in renames.values():
            renames[old] = new
    return renames


def compare(old, new):
    """`{owner: {"added", "removed", "moved": names, "renamed": {old: new}}}`, changed owners only."""
    changes = {}
    empty = {"declared": set(), "methods": set()}
    for owner in sorted(old.keys() | new.keys()):
        before, after = old.get(owner, empty), new.get(owner, empty)
        gone = before["declared"] - after["declared"]
        moved = gone & after["methods"]
        removed = gone - moved
        # A name that was inherited before is not new to the class's users.
        added = after["declared"] - before["declared"] - before["methods"]
        renamed = pair_renames(removed, added)
        change = {
            "added": added - set(renamed.values()),
            "removed": removed - renamed.keys(),
            "moved": moved,
            "renamed": renamed,
        }
        if any(change.values()):
            changes[owner] = change
    return changes


def unknown_to_table(rows, table):
    """The rows whose method the table does not list for the class, and those of the
    classes the table does not have: `([(owner, name)], {owner: names})`."""
    unknown, unlisted = [], collections.defaultdict(list)
    for owner, name in sorted(rows):
        entry = table.get(owner)
        if not is_public(name):
            continue
        if entry is None:
            unlisted[owner].append(name)
        elif name not in entry["declared"] | entry["methods"]:
            unknown.append((owner, name))
    return unknown, dict(unlisted)


def ask_rakudo(raku, unlisted):
    """`(release, [(owner, name, class exists)])`: the pairs a running Rakudo does not have."""
    request = "".join("\t".join((owner, *names)) + "\n" for owner, names in unlisted.items())
    run = subprocess.run([raku, "-e", PROBE], input=request, stdout=subprocess.PIPE, text=True)
    if run.returncode != 0:
        sys.exit(f"{raku} could not look the classes up")
    release, unknown = "?", []
    for line in run.stdout.splitlines():
        kind, *fields = line.split("\t")
        if kind == "RELEASE":
            release = fields[0]
        elif kind == "NOCLASS":
            unknown += [(fields[0], name, False) for name in unlisted[fields[0]]]
        elif kind == "NOMETHOD":
            unknown.append((*fields, True))
    return release, unknown


def report(old, new, rows, ask):
    old_release, old_table = old
    new_release, new_table = new
    lines = [f"RakuAST methods, Rakudo {old_release} -> {new_release}"]
    changes = compare(old_table, new_table)
    todo = 0
    for owner, change in changes.items():
        lines.append("")
        lines.append(
            owner
            + ("  (class gone)" if owner not in new_table else "")
            + ("  (class new)" if owner not in old_table else "")
        )
        entries = [("renamed", name, f"{name} -> {to}") for name, to in sorted(change["renamed"].items())]
        entries += [(kind, name, name) for kind in ("removed", "moved") for name in sorted(change[kind])]
        for kind, name, text in entries:
            has_row = (owner, name) in rows
            todo += has_row
            lines.append(f"  {kind:8} {text}  [{'mutsu has a row' if has_row else 'no row in mutsu'}]")
        if change["added"]:
            lines.append(f"  added    {' '.join(sorted(change['added']))}")
    if not changes:
        lines += ["", "no class changed its public methods"]
    lines += ["", f"removed, moved or renamed methods mutsu has a row for: {todo}"]

    unknown, unlisted = unknown_to_table(rows, new_table)
    unknown = [(owner, name, True) for owner, name in unknown]
    if unlisted:
        asked, missing = ask(unlisted)
        if asked != new_release:
            lines += ["", f"WARNING: {len(unlisted)} classes were looked up in Rakudo {asked}, not {new_release}"]
        unknown += missing
    lines += ["", f"Rows for methods Rakudo {new_release} does not have: {len(unknown)}"]
    for owner, name, has_class in sorted(unknown):
        lines.append(f"  {owner}.{name}" + ("" if has_class else "  (no such class)"))
    return "\n".join(lines)


def self_test():
    head = "# Rakudo method tables, generated by scripts/gen-rakudo-method-tables.raku on rakudo "
    old = parse_table(
        f"{head}1\n"
        "declared\tRakuAST::A\tset-body\tkept\tIMPL-X\tlifted\tgone\n"
        "methods\tRakuAST::A\tset-body\tkept\tIMPL-X\tlifted\tgone\tparent\n"
        "declared\tRakuAST::Old\tm\nmethods\tRakuAST::Old\tm\n"
        "declared\tStr\tuc\n"
    )
    new = parse_table(
        f"{head}2\n"
        "declared\tRakuAST::A\treplace-body\tkept\tIMPL-Y\tparent\n"
        "methods\tRakuAST::A\treplace-body\tkept\tIMPL-Y\tlifted\tparent\n"
        "declared.e\tRakuAST::A\tonly-in-e\n"
    )
    assert (old[0], new[0]) == ("1", "2")
    assert compare(old[1], new[1]) == {
        "RakuAST::A": {
            "added": {"only-in-e"},
            "removed": {"gone"},
            "moved": {"lifted"},
            "renamed": {"set-body": "replace-body"},
        },
        "RakuAST::Old": {"added": set(), "removed": {"m"}, "moved": set(), "renamed": {}},
    }
    rows = parse_rows(
        "ROW\tRakuAST::A\tset-body\t0\tPure\t-\t-\n"
        "ROW\tRakuAST::A\tkept\t0\tPure\t-\t-\n"
        "ROW\tRakuAST::Old\tm\t0\tPure\t-\t-\n"
        "ROW\tStr\tuc\t0\tPure\t-\t-\n"
    )
    assert unknown_to_table(rows, new[1]) == (
        [("RakuAST::A", "set-body")],
        {"RakuAST::Old": ["m"]},
    )
    text = report(old, new, rows, lambda unlisted: ("3", [("RakuAST::Old", "m", False)]))
    assert "looked up in Rakudo 3, not 2" in text
    assert "does not have: 2\n  RakuAST::A.set-body\n  RakuAST::Old.m  (no such class)" in text
    assert "renamed  set-body -> replace-body  [mutsu has a row]" in text
    assert "removed  gone  [no row in mutsu]" in text
    assert "IMPL-" not in text
    print("rakuast-method-drift: self-test ok")


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("--old", default="HEAD", help="file or git revision (default: HEAD)")
    parser.add_argument("--new", default=str(ROOT / TABLE), help="file or git revision (default: the working tree)")
    parser.add_argument("--rows-from", metavar="FILE", help="read the row dump from FILE instead of running cargo")
    parser.add_argument("--raku", default="raku", help="the Rakudo to look the table's missing classes up in")
    parser.add_argument("--self-test", action="store_true", help="check the comparison on built-in data")
    args = parser.parse_args()
    if args.self_test:
        self_test()
        return
    old, new = read_table(args.old), read_table(args.new)
    rows = read_rows(args.rows_from)
    print(report(old, new, rows, lambda unlisted: ask_rakudo(args.raku, unlisted)))


if __name__ == "__main__":
    main()
