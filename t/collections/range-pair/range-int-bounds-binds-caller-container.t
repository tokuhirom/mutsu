use Test;

# `Range.int-bounds($from is rw, $to is rw)` writes the caller's variables
# through their containers (ADR-19693 D1, stage 5): the running frame's slot is
# promoted in place, as for a method's `is rw` parameter, and no by-name write
# is queued. Expected values are rakudo 2026.11's.

plan 9;

my ($a, $b);
is (1..5).int-bounds($a, $b), True, 'answers True for integer bounds';
is "$a $b", '1 5', 'writes both variables';

sub inner { my ($x, $y); my &peek = { "$x $y" }; (2..^9).int-bounds($x, $y); peek() }
is inner(), '2 8', 'a closure over the variables sees the bounds';

my Int $t; my $u;
(3..4).int-bounds($t, $u);
is "$t $u", '3 4', 'a typed variable is written';

sub via($r) { my ($p, $q); $r.int-bounds($p, $q); "$p $q" }
is via(10..20), '10 20', 'inside a routine';

my ($m, $n) = 'x', 'y';
is (1.5..3).int-bounds($m, $n), False, 'answers False without integer bounds';
is "$m $n", 'x y', 'and leaves the variables alone';

class C { method go { my ($f, $g); (7..8).int-bounds($f, $g); "$f $g" } }
is C.new.go, '7 8', 'inside a method';

my @seen;
for ^2 { my ($i, $j); (5..$_+5).int-bounds($i, $j); @seen.push("$i $j") }
is-deeply @seen, ['5 5', '5 6'], 'fresh variables on each loop iteration';
