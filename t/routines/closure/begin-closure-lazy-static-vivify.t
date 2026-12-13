use Test;

# A scope variable that a nested BEGIN gave a static cell takes the cell's
# value when the scope first touches it, not when the scope is entered, so a
# BEGIN-time closure that writes the cell between the two is seen
# (ADR-21236). Each row runs as its own program; every expectation is what
# rakudo 2026.11 prints.

plan 30;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

for (
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃5
⦄, 'A',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w }⦄, q⦃(Any)
(Any)
⦄, 'B',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..2 { my $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w } }⦄, q⦃1
2
⦄, 'C',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my @w; BEGIN { $c = { @w.push(5) } }; $c(); say @w }⦄, q⦃[5]
⦄, 'D',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my %h; BEGIN { $c = { %h<a> = 1 } }; $c(); say %h }⦄, q⦃{a => 1}
⦄, 'D3',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my Int $w; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃5
⦄, 'E',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w is default(3); BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃5
⦄, 'F',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $r := $w; $c(); say $r }⦄, q⦃(Any)
⦄, 'G',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w } }; $w = 3; say $c() }⦄, q⦃(Any)
⦄, 'I',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w }; $c(); say $f() }⦄, q⦃5
⦄, 'J',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my Int:D $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃1
⦄, 'K',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my ($a, $b); BEGIN { $c = { $a = 5; $b = 6 } }; $c(); say $a, " ", $b }⦄, q⦃5 6
⦄, 'L',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; say $w } }⦄, q⦃(Any)
(Any)
⦄, 'M',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w = 7 }; $f(); say $c.(); say $w }⦄, q⦃5
7
⦄, 'N',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; sub r($x is rw) { $x = 8 }; r($w); $c(); say $w }⦄, q⦃8
⦄, 'O',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { { $w }() }; $c(); say $f() }⦄, q⦃5
⦄, 'P',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; my $f = { $w := 9 }; $c(); $f(); say $w }⦄, q⦃9
⦄, 'Q',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say MY::<$w> }⦄, q⦃5
⦄, 'R',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; $c(); say EVAL q[$w] }⦄, q⦃5
⦄, 'S',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my @w is default(1); BEGIN { $c = { @w.push(5) } }; $c(); say @w }⦄, q⦃[5]
⦄, 'U',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w = 1; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃1
⦄, 'V',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my @w; BEGIN { $c = { @w.push(5) } }; say $c(); say @w }⦄, q⦃[5]
[5]
⦄, 'D1',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..3 { my $w; BEGIN { $c = { $w = ($w // 0) + 5 } }; print $w.raku; $c(); say $w.raku } }⦄, q⦃AnyAny
55
1010
⦄, 'C2',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { multi trait_mod:<is>(Variable $v, :$marked!) { }; my $w is marked; BEGIN { $c = { $w = 5 } }; $c(); say $w }⦄, q⦃5
⦄, 'T',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { multi trait_mod:<is>(Variable $v, :$marked!) { }; my $w is marked; BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w }⦄, q⦃(Any)
(Any)
⦄, 'T2',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { my $w; BEGIN { $c = { $w = 5 } }; if True { $c(); say $w } }⦄, q⦃5
⦄, 'W',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; $c(); say $w } }⦄, q⦃(Any)
(Any)
⦄, 'M2',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..2 { state $w; BEGIN { $c = { $w = ($w // 0) + 1 } }; say $w; $c() } }⦄, q⦃(Any)
(Any)
⦄, 'M3',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { sub f { state $n = 0; BEGIN { $c = { $n } }; $n++ }; f(); f(); say f() }⦄, q⦃2
⦄, 'M4',
    q⦃use MONKEY-SEE-NO-EVAL; my $c; { for 1..3 { state @s; BEGIN { $c = { @s.push(9) } }; @s.push($_); say @s } }⦄, q⦃[1]
[1 2]
[1 2 3]
⦄, 'M5',
) -> $code, $out, $row {
    is run-code($code), $out, "row $row";
}
