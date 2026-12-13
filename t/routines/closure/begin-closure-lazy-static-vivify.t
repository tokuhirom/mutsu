use Test;

# A scope variable that a nested BEGIN gave a static cell takes the cell's
# value when the scope first touches it, not when the scope is entered, so a
# BEGIN-time closure that writes the cell between the two is seen
# (ADR-21236). Each row runs as its own program and is named after the
# ADR's row; every expectation is what rakudo 2026.11 prints.

plan 35;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

for (
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃5
⦄, 'A',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w }⦄,
        q⦃(Any)
(Any)
⦄, 'B',
    q⦃my $c; { for 1..2 { my $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w } }⦄,
        q⦃1
2
⦄, 'C',
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; $c(); say @w }⦄,
        q⦃[5]
⦄, 'D',
    q⦃my $c; { my %h; BEGIN { $c = { %h<a> = 1 } }; $c(); say %h }⦄,
        q⦃{a => 1}
⦄, 'D3',
    q⦃my $c; { my Int $w; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃5
⦄, 'E',
    q⦃my $c; { my $w is default(3); BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃5
⦄, 'F',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $r := $w; $c(); say $r }⦄,
        q⦃(Any)
⦄, 'G',
    q⦃my $c; { my $w; BEGIN { $c = { $w } }; $w = 3; say $c() }⦄,
        q⦃(Any)
⦄, 'I',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w }; $c(); say $f() }⦄,
        q⦃5
⦄, 'J',
    q⦃my $c; { my Int:D $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃1
⦄, 'K',
    q⦃my $c; { my ($a, $b); BEGIN { $c = { $a = 5; $b = 6 } }; $c(); say $a, " ", $b }⦄,
        q⦃5 6
⦄, 'L',
    q⦃my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; say $w } }⦄,
        q⦃(Any)
(Any)
⦄, 'M',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w = 7 }; $f(); say $c.(); say $w }⦄,
        q⦃5
7
⦄, 'N',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; sub r($x is rw) { $x = 8 }; r($w); $c(); say $w }⦄,
        q⦃8
⦄, 'O',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { { $w }() }; $c(); say $f() }⦄,
        q⦃5
⦄, 'P',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w := 9 }; $c(); $f(); say $w }⦄,
        q⦃9
⦄, 'Q',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say MY::<$w> }⦄,
        q⦃5
⦄, 'R',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say EVAL q[$w] }⦄,
        q⦃5
⦄, 'S',
    q⦃my $c; { my @w is default(1); BEGIN { $c = { @w.push(5) } }; $c(); say @w }⦄,
        q⦃[5]
⦄, 'U',
    q⦃my $c; { my $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃1
⦄, 'V',
    q⦃my $c; { my @w; BEGIN { $c = { @w.push(5) } }; say $c(); say @w }⦄,
        q⦃[5]
[5]
⦄, 'D1',
    q⦃my $c; { for 1..3 { my $w; BEGIN { $c = { $w = ($w // 0) + 5 } }; print $w.raku; $c(); say $w.raku } }⦄,
        q⦃AnyAny
55
1010
⦄, 'C2',
    q⦃my $c; { multi trait_mod:<is>(Variable $v, :$marked!) { }; my $w is marked; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄,
        q⦃5
⦄, 'T',
    q⦃my $c; { multi trait_mod:<is>(Variable $v, :$marked!) { }; my $w is marked; BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w }⦄,
        q⦃(Any)
(Any)
⦄, 'T2',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; if True { $c(); say $w } }⦄,
        q⦃5
⦄, 'W',
    q⦃my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w } }⦄,
        q⦃(Any)
(Any)
⦄, 'M2',
    q⦃my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; say $w; $c() } }⦄,
        q⦃(Any)
(Any)
⦄, 'M3',
    q⦃my $c; { sub f { state $n = 0; BEGIN { $c = { $n } }; $n++ }; f(); f(); say f() }⦄,
        q⦃2
⦄, 'M4',
    q⦃my $c; { for 1..3 { state @s; BEGIN { $c = { @s.push(9) } }; @s.push($_); say @s } }⦄,
        q⦃[1]
[1 2]
[1 2 3]
⦄, 'M5',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 5 } }; say $c() + ($w // 0) }⦄,
        q⦃10
⦄, 'X',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 7 } }; say "got {$c()} " ~ ($w // 'none') }⦄,
        q⦃got 7 7
⦄, 'X2',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 3 } }; say ($w // 'none') ~ " {$c()}"; say $w }⦄,
        q⦃none 3
(Any)
⦄, 'X3',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 2 } }; say $c() == 2 && $w == 2 ?? 'seen' !! 'stale' }⦄,
        q⦃seen
⦄, 'X4',
    q⦃my $c; { my $w; BEGIN { $c = { $w = 4 } }; $c(); my $x = $w + 1; $w = 9; say "$x $w" }⦄,
        q⦃5 9
⦄, 'X5',
) -> $code, $out, $row {
    is run-code($code), $out, "row $row";
}
