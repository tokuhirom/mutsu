#!/usr/bin/env python3
"""The table of scope shapes: which declaration does a name mean? (ADR-23781 D8)

    scripts/scope-shapes.py generate          write t/fixtures/scope-shapes/ (needs `raku`)
    scripts/scope-shapes.py known MUTSU       re-cut the lists of known differences
    scripts/scope-shapes.py show MUTSU        print every line that differs from Rakudo

The table crosses three things, and one program covers one (declaration, scope)
pair with one printed line for each use:

- the declaration: `my $`, `our`, `state`, `constant`, a class, a parameter ...
- the scope it is made in: a block, a loop, a routine, a class body, EVAL ...
- the use: directly, from a closure, from a named sub, in a string, in a regex,
  after a store, after the scope has ended ...

Every program declares the name once outside the scope (`outer`) and once inside
(`inner`), so a printed line tells which declaration the use reached.

One fixture file holds all scopes of one declaration: the program, what Rakudo
prints, and the labels of the lines mutsu still gets wrong. The tests
`t/vm/scope/scope-shapes-*.t` fail when a line differs that is not listed, and
also when a listed line is right: whoever fixes a line re-cuts the list with
`known`, which must only ever remove labels.
"""
import pathlib
import re
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

ROOT = pathlib.Path(__file__).resolve().parent.parent
FIXTURES = ROOT / "t/fixtures/scope-shapes"

# file: (outer declaration, inner declaration, term, store or None)
KINDS = {
    "my-scalar": ("my $v = 'outer';", "my $v = 'inner';", "$v", "$v = 'set';"),
    "my-array": ("my @v = 'outer';", "my @v = 'inner';", "@v[0]", "@v[0] = 'set';"),
    "my-hash": ("my %v = k => 'outer';", "my %v = k => 'inner';", "%v<k>", "%v<k> = 'set';"),
    "my-str-scalar": ("my Str $v = 'outer';", "my Str $v = 'inner';", "$v", "$v = 'set';"),
    "my-over-our": ("our $v = 'outer';", "my $v = 'inner';", "$v", "$v = 'set';"),
    "our-scalar": ("my $v = 'outer';", "our $v = 'inner';", "$v", "$v = 'set';"),
    "state-scalar": ("my $v = 'outer';", "state $v = 'inner';", "$v", "$v = 'set';"),
    "constant": ("constant V = 'outer';", "constant V = 'inner';", "V", None),
    "sigilless": ("my \\v = 'outer';", "my \\v = 'inner';", "v", None),
    "my-code": ("my &v = { 'outer' };", "my &v = { 'inner' };", "v()", "&v = { 'set' };"),
    "my-sub": ("my sub v { 'outer' }", "my sub v { 'inner' }", "v()", None),
    "my-class": (
        "my class V { method m { 'outer' } }",
        "my class V { method m { 'inner' } }",
        "V.m",
        None,
    ),
}

# scope: (before the body, after it)
SCOPES = {
    "mainline": ("", ""),
    "block": ("{", "}"),
    "nested block": ("{ {", "} }"),
    "if": ("if 1 {", "}"),
    "else": ("if 0 { } else {", "}"),
    "for": ("for 1..2 {", "}"),
    "while": ("my $n = 0; while $n++ < 2 {", "}"),
    "given": ("given 1 {", "}"),
    "do": ("my $done = do {", "1 };"),
    "try": ("try {", "}; say \"died: $!\" if $!;"),
    "pointy block": ("my $code = -> $p {", "}; $code(1); $code(2);"),
    "sub": ("sub code {", "}; code(); code();"),
    "method": ("class K { method code {", "} }; K.code; K.code;"),
    "class body": ("class K {", "}"),
    "class body, role in the unit": ("role R { }; class Q does R { }; class K {", "}"),
    "role body": ("role K {", "}; class Q does K { }"),
    "module body": ("module K {", "}"),
    "module body, role in the unit": ("role R { }; class Q does R { }; module K {", "}"),
    "sub in a module": ("module K { our sub code {", "} }; K::code();"),
    "EVAL": ("EVAL q:to/END/;\n", "\nEND\n"),
    "map": ("(1, 2).map({", "}).sink;"),
    "gather": ("my @g = gather {", "take 1 }; @g.elems;"),
    "LEAVE phaser": ("{ LEAVE {", "} }"),
}

# Shapes that declare the name themselves:
# (outer declaration, before the body, after it, term, store or None)
BOUND = {
    "sub parameter": ("my $v = 'outer';", "sub code($v) {", "}; code('inner');", "$v", None),
    "copy parameter": (
        "my $v = 'outer';",
        "sub code($v is copy) {",
        "}; code('inner');",
        "$v",
        "$v = 'set';",
    ),
    "rw parameter": (
        "my $v = 'outer'; my $a = 'inner';",
        "sub code($v is rw) {",
        "}; code($a); say \"argument=$a\";",
        "$v",
        "$v = 'set';",
    ),
    "optional parameter": ("my $v = 'outer';", "sub code($v = 'inner') {", "}; code();", "$v", None),
    "pointy parameter": ("my $v = 'outer';", "-> $v {", "}('inner');", "$v", None),
    "method parameter": (
        "my $v = 'outer';",
        "class K { method code($v) {",
        "} }; K.code('inner');",
        "$v",
        None,
    ),
    "loop variable": ("my $v = 'outer';", "for 'inner', 'inner2' -> $v {", "}", "$v", None),
    "rw loop variable": (
        "my $v = 'outer'; my @a = 'inner', 'inner2';",
        "for @a <-> $v {",
        "}; say \"array=@a[]\";",
        "$v",
        "$v = 'set';",
    ),
    "if parameter": ("my $v = 'outer';", "if 'inner' -> $v {", "}", "$v", None),
    "topic": ("$_ = 'outer';", "given 'inner' {", "}", "$_", None),
    "placeholder": ("my $v = 'outer';", "{ my $dummy = $^v;", "}('inner');", "$^v", None),
    "array parameter": (
        "my @v = 'outer';",
        "sub code(@v) {",
        "}; code(['inner']);",
        "@v[0]",
        "@v[0] = 'set';",
    ),
    "hash parameter": (
        "my %v = k => 'outer';",
        "sub code(%v) {",
        "}; code({k => 'inner'});",
        "%v<k>",
        "%v<k> = 'set';",
    ),
    "code parameter": ("my &v = { 'outer' };", "sub code(&v) {", "}; code({ 'inner' });", "v()", None),
    "sigilless parameter": ("my \\v = 'outer';", "sub code(\\v) {", "}; code('inner');", "v", None),
    "attribute": (
        "my $v = 'outer';",
        "class K { has $.v = 'inner'; method code {",
        "} }; K.new.code;",
        "$!v",
        "$!v = 'set';",
    ),
}


def uses(term, store):
    """The statements that use `term`, each printing one `label=value` line."""
    in_string = f'"{{{term}}}"' if term[0].isalpha() else f'"{term}"'
    if "$^" in term:  # a placeholder belongs to its own block
        return [f"say 'direct=', {term};", f"say 'string=', {in_string};"]
    expressions = {
        "direct": term,
        "closure": f"(-> {{ {term} }})()",
        "nested closure": f"do {{ {{ {term} }}() }}",
        "string": in_string,
        "string in closure": f"(-> {{ {in_string} }})()",
        "map": f"(1,).map({{ {term} }}).join",
        "gather": f"(gather {{ take {term} }}).join",
        "parameter default": f"(-> $q = {term} {{ $q }})()",
        "regex": f"('inner outer set' ~~ /<{{ {term} }}>/) // 'no match'",
        "EVAL": f"EVAL('{term}')",
    }
    lines = [
        f"say '{label}=', (try {{ {code} }}) // 'undefined';" for label, code in expressions.items()
    ]
    lines += [
        f"sub named {{ {term} }};",
        "say 'named sub=', (try { named() }) // 'undefined';",
        f"@later.push: {{ {term} }};",
    ]
    if store:
        lines += [
            store,
            f"say 'after store=', {term}, ' ', (try {{ named() }}) // 'undefined';",
            f"(-> {{ {store.replace('set', 'set2')} }})();",
            f"say 'after store in closure=', {term}, ' ', @later[*-1]();",
        ]
    return lines


AFTER = "say 'after the scope=', @later.map({ (try .()) // 'undefined' }).join(' ');"


def shapes():
    """`{file: {scope: program}}`."""
    table = {}
    for kind, (outer, inner, term, store) in KINDS.items():
        table[kind] = {}
        for scope, (before, after) in SCOPES.items():
            nested = scope != "mainline"
            table[kind][scope] = "\n".join(
                ["my @later;"]
                + ([outer] if nested else [])
                + ([before] if before else [])
                + [inner]
                + uses(term, store)
                + ([after] if after else [])
                + ([f"say 'outside=', (try {{ {term} }}) // 'undefined';"] if nested else [])
                + [AFTER]
            )
    table["bound-name"] = {}
    for shape, (outer, before, after, term, store) in BOUND.items():
        outside = term.replace("$!", "$").replace("$^", "$")
        table["bound-name"][shape] = "\n".join(
            ["my @later;", outer, before]
            + uses(term, store)
            + [after, f"say 'outside=', (try {{ {outside} }}) // 'undefined';", AFTER]
        )
    return table


def run(binary, program):
    done = subprocess.run(
        [binary, "-"], input=program, capture_output=True, text=True, timeout=60, errors="replace"
    )
    return done.stdout.splitlines(), done.returncode


def labels_that_differ(expected, got):
    """The labels of the expected lines that are not printed in their place."""
    wrong = {}
    for i, line in enumerate(expected):
        if i >= len(got) or got[i] != line:
            wrong[line.split("=")[0]] = True
    if len(got) > len(expected):
        wrong["extra output"] = True
    return list(wrong)


def write(kind, entries):
    FIXTURES.mkdir(parents=True, exist_ok=True)
    out = ["# Generated by scripts/scope-shapes.py; do not edit."]
    for scope, (program, expected, known) in entries.items():
        out += [f"=== {scope}", program, "--- rakudo", *expected, "--- differs", *known]
    (FIXTURES / f"{kind}.txt").write_text("\n".join(out) + "\n")


def read(kind):
    entries = {}
    text = (FIXTURES / f"{kind}.txt").read_text()
    for part in re.split(r"^=== ", text, flags=re.M)[1:]:
        scope, rest = part.split("\n", 1)
        program, rest = rest.split("\n--- rakudo\n")
        expected, known = ("\n" + rest).split("\n--- differs\n")
        entries[scope] = (program, expected.split("\n")[1:], known.splitlines())
    return entries


def generate():
    for kind, programs in shapes().items():
        with ThreadPoolExecutor(4) as pool:
            answers = pool.map(lambda p: run("raku", p), programs.values())
        old = read(kind) if (FIXTURES / f"{kind}.txt").exists() else {}
        entries = {}
        for (scope, program), (lines, status) in zip(programs.items(), answers):
            if status:
                # Rakudo refuses the declaration there (`our` in a role body).
                print(f"{kind} / {scope}: refused by Rakudo, left out")
                continue
            entries[scope] = (program, lines, old.get(scope, ("", [], []))[2])
        write(kind, entries)


def known(binary, record):
    programs = differing = 0
    for path in sorted(FIXTURES.glob("*.txt")):
        kind, entries = path.stem, read(path.stem)
        with ThreadPoolExecutor(4) as pool:
            answers = pool.map(lambda e: run(binary, e[0])[0], entries.values())
        for (scope, (program, expected, _)), got in zip(list(entries.items()), answers):
            wrong = labels_that_differ(expected, got)
            programs += 1
            differing += bool(wrong)
            entries[scope] = (program, expected, wrong)
            if wrong and not record:
                print(f"{kind} / {scope}")
                for i in range(max(len(expected), len(got))):
                    want = expected[i] if i < len(expected) else "(nothing)"
                    have = got[i] if i < len(got) else "(nothing)"
                    if want != have:
                        print(f"    Rakudo: {want}\n    mutsu:  {have}")
        if record:
            write(kind, entries)
    print(f"{programs} programs, {differing} differ from Rakudo")


if __name__ == "__main__":
    match sys.argv[1:]:
        case ["generate"]:
            generate()
        case ["known", binary]:
            known(binary, True)
        case ["show", binary]:
            known(binary, False)
        case _:
            sys.exit(__doc__)
