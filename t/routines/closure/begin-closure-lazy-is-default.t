use Test;

# A scalar with a literal `is default` that a nested BEGIN's closure reaches
# takes its static cell's value at its first touch, like a plain one
# (ADR-21236 row F2, #21771), and keeps its default. Each row runs as its own
# program; every expectation is what rakudo 2026.11 prints.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

for (
    q⦃my $c; { my $w is default(3); BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w }⦄,
        q⦃3
3
⦄, 'F2',
    q⦃my $c; { my $w is default(3); BEGIN { $c = { $w = 5 } }; $c(); say $w; $w = Nil; say $w }⦄,
        q⦃5
3
⦄, 'F2 written before the first touch',
    q⦃my $c; { for 1..2 { my $w is default(3); BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w } }⦄,
        q⦃4
5
⦄, 'F2 in a loop',
    q⦃my $c; { my Int $w is default(7); BEGIN { $c = { $w } }; say $c(); $w = 2; say $c(), $w }⦄,
        q⦃7
72
⦄, 'typed, read through the closure',
    q⦃my $c; { my $w is default(3); BEGIN { $c = { $w } }; $w = 4; say $c(); $w = Nil; say $c() }⦄,
        q⦃3
3
⦄, 'closure reads the static cell, not the entry',
) -> $code, $out, $row {
    is run-code($code), $out, "row $row";
}
