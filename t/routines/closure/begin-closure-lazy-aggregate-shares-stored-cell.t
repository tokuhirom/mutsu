use Test;

# An `@`/`%` that a nested BEGIN gave a static cell starts each entry with a
# fresh container and, at its first touch, binds the cell once something has
# stored into it; a whole assignment detaches it again (ADR-21236 amendment 2,
# #21798). Each row runs as its own program; every expectation is what
# rakudo 2026.11 prints, except row R5 (rakudo divergence C23: rakudo prints
# [2] / [2, 2] / [2, 2, 2]).

plan 30;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

for (
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; $c(); say @w }⦄,
        q⦃[5]
⦄, 'D',
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; say $c(); say @w }⦄,
        q⦃[5]
[5]
⦄, 'D1',
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; say @w; $c(); say @w }⦄,
        q⦃[]
[]
⦄, 'D2',
    q⦃my $c; { my %h; BEGIN { $c = { %h<a> = 1 } }; $c(); say %h }⦄,
        q⦃{a => 1}
⦄, 'D3',
    q⦃my $c; for 1..3 { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); @w.push(1); say @w.raku }⦄,
        q⦃[][1]
[5][5, 5, 1]
[5, 5, 1][5, 5, 1, 5, 1]
⦄, 'D4',
    q⦃my $c; sub f { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku }; f() for 1..3⦄,
        q⦃[][]
[5][5, 5]
[5, 5][5, 5, 5]
⦄, 'sub-D2',
    q⦃my $c; for 1..3 { my @w; BEGIN { @w.push(0); $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku }⦄,
        q⦃[0][0, 5]
[0, 5][0, 5, 5]
[0, 5, 5][0, 5, 5, 5]
⦄, 'begin-touches',
    q⦃my $c; sub f { my @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; @w.push(1); say @w.raku }; f(); f(); $c(); f(); f()⦄,
        q⦃[][1]
[][1]
[5][5, 1]
[5, 1][5, 1, 1]
⦄, 'R1',
    q⦃my $c; sub f { my @w; BEGIN { $c = { @w.push(5) } }; $c(); print @w.raku; $c(); say @w.raku }; f() for 1..3⦄,
        q⦃[5][5, 5]
[5, 5, 5][5, 5, 5, 5]
[5, 5, 5, 5, 5][5, 5, 5, 5, 5, 5]
⦄, 'R2',
    q⦃my $c; sub f { my @w; BEGIN { $c = { @w } }; print @w.raku; @w.push(1); say @w.raku }; f(); $c(); f(); f()⦄,
        q⦃[][1]
[][1]
[][1]
⦄, 'R3',
    q⦃sub f { my @w; BEGIN { @w.elems }; @w.push(2); say @w.raku }; f() for 1..3⦄,
        q⦃[2]
[2]
[2]
⦄, 'R4',
    q⦃my $c; sub f { my @w; my $g = { @w.push(2) }; BEGIN { $c = { @w.push(5) } }; $g(); $c(); say @w.raku }; f() for 1..3⦄,
        q⦃[2]
[5, 2, 5]
[5, 2, 5, 2, 5]
⦄, 'R6',
    q⦃sub arr { my @a; BEGIN @a.push(1); @a.push(2); @a.join(",") }; say arr(); say arr()⦄,
        q⦃1,2
1,2,2
⦄, '10333',
    q⦃my $c; sub f { my Int @w; BEGIN { $c = { @w.push(5) } }; print @w.raku; $c(); say @w.raku, @w.of.^name }; f() for 1..2⦄,
        q⦃Array[Int].new()Array[Int].new()Int
Array[Int].new(5)Array[Int].new(5, 5)Int
⦄, 'typed',
    q⦃my $c; sub f { my %w; BEGIN { $c = { %w<a>++ } }; print %w.raku; $c(); say %w.raku }; f() for 1..3⦄,
        q⦃{}{}
{:a(1)}{:a(2)}
{:a(2)}{:a(3)}
⦄, 'hash',
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; $c(); say "{@w}"; say @w }⦄,
        q⦃5
[5]
⦄, 'interp',
    q⦃my $c; my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w = (9,); $d() }; f() for 1..2⦄,
        q⦃[5]
[5, 5]
⦄, 'R8',
    q⦃my $c; my $d; sub f { my %w; BEGIN { $c = { %w<a> = 1 }; $d = { say %w.raku } }; $c(); %w = (b=>2); $d() }; f() for 1..2⦄,
        q⦃{:a(1)}
{:a(1)}
⦄, 'R8-hash',
    q⦃sub f { my @w; BEGIN { @w = 1..* }; say @w[^3] }; f() for 1..3⦄,
        q⦃(1 2 3)
(1 2 3)
(1 2 3)
⦄, 'R10',
    q⦃my $c; sub f { my @w; BEGIN { $c = { @w.push(5) } }; $c(); @w = (9,); @w.push(1); say @w.raku }; f() for 1..2⦄,
        q⦃[9, 1]
[9, 1]
⦄, 'after-assign-push',
    q⦃my $c; my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w[0] = 7; $d() }; f() for 1..2⦄,
        q⦃[7]
[7, 5]
⦄, 'R9',
    q⦃my $c; my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w = @w.map(* + 1); say @w.raku; $d() }; f() for 1..2⦄,
        q⦃[6]
[5]
[6, 6]
[5, 5]
⦄, 'assign-reads-shared',
    q⦃my $c; my $d; sub f { my Int @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w = (9,); say @w.of.^name; $d() }; f() for 1..2⦄,
        q⦃Int
Array[Int].new(5)
Int
Array[Int].new(5, 5)
⦄, 'R8-typed',
    q⦃my $c; my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); @w .= reverse; @w.push(3); say @w.raku; $d() }; f() for 1..2⦄,
        q⦃[5, 3]
[5]
[5, 5, 3]
[5, 5]
⦄, 'dot-assign',
    q⦃my $c; my $d; sub f { my @w; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); my $g = { @w = (8,) }; $g(); say @w.raku; $d() }; f() for 1..2⦄,
        q⦃[8]
[5]
[8]
[5, 5]
⦄, 'assign-in-closure',
    q⦃sub f { my @w; BEGIN { @w.push(1); @w.shift }; @w.push(2); say @w.raku }; f() for 1..3⦄,
        q⦃[2]
[2]
[2]
⦄, 'R5',
    q⦃my $c; my $d; sub f { my @w; my $x; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); ($x, @w) = 1, 9; say @w.raku; $d() }; f() for 1..2⦄,
        q⦃[9]
[5]
[9]
[5, 5]
⦄, 'list-assign',
    q⦃my $c; my $d; sub f { my %w; my $x; BEGIN { $c = { %w<a> = 5 }; $d = { say %w.raku } }; $c(); ($x, %w) = 1, b => 9; say %w.raku; $d() }; f() for 1..2⦄,
        q⦃{:b(9)}
{:a(5)}
{:b(9)}
{:a(5)}
⦄, 'list-assign-hash',
    q⦃my $c; my $d; sub f { my @w; my $x; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; $c(); ($x, @w) = (7, |@w); say @w.raku; $d() }; f() for 1..2⦄,
        q⦃[5]
[5]
[5, 5]
[5, 5]
⦄, 'list-assign-reads-shared',
    q⦃my $c; my $d; sub f { my @w; my $x; BEGIN { $c = { @w.push(5) }; $d = { say @w.raku } }; ($x, @w) = 1, 9; say @w.raku; $c(); $d() }; f() for 1..2⦄,
        q⦃[9]
[5]
[9]
[5, 5]
⦄, 'list-assign-before-store',
) -> $code, $out, $row {
    is run-code($code), $out, "row $row";
}
