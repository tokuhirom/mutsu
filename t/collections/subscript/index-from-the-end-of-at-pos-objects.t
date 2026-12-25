use Test;

# Verified against rakudo 2026.11.
# `$obj[*-1]` counts from the object's own `elems` whenever its class answers
# `AT-POS`, whether or not it does `Positional`.

plan 31;

class R { method AT-POS($i) { "p$i" }; method elems { 5 } }
my $r = R.new;
is $r[*-1], 'p4', 'a single index from the end';
is-deeply $r[*-2, *-1], ('p3', 'p4'), 'a list of indices from the end';
is-deeply $r[0, *-1], ('p0', 'p4'), 'mixed with a plain index';
is-deeply $r[*-1, 0..1], ('p4', ('p0', 'p1')), 'mixed with a range';
is-deeply $r[*-2 .. *-1], ('p3', 'p4'), 'a range from the end';
is-deeply $r[2 .. *-1], ('p2', 'p3', 'p4'), 'a range to the end';
my $from-end = *-1;
is R.new[$from-end], 'p4', 'an index held in a variable';
is R.new[{ $_ - 2 }], 'p3', 'a block as an index';

role Rl { method AT-POS($i) { "r$i" }; method elems { 3 } }
class C does Rl {}
is C.new[*-1], 'r2', 'AT-POS from a role';
class D is R {}
is D.new[*-1], 'p4', 'AT-POS from a parent class';
class Hd { has @.b handles <AT-POS elems> = 1, 2, 3 }
is Hd.new[*-1], 3, 'a delegated AT-POS';
is-deeply Hd.new[*-1, 0], (3, 1), 'a delegated AT-POS, two indices';

class W { has @.b = 1, 2, 3; method AT-POS($i) is rw { @!b[$i] }; method elems { 3 } }
my $w = W.new;
$w[*-1] = 9;
is-deeply $w.b, [1, 2, 9], 'assignment through an rw AT-POS';
$w[*-1] += 1;
is-deeply $w.b, [1, 2, 10], 'compound assignment';
$w[*-1]++;
is-deeply $w.b, [1, 2, 11], 'increment';
$w[0, *-1] = 7, 8;
is-deeply $w.b, [7, 2, 8], 'slice assignment';

my @got;
class As { method AT-POS($i) { }; method elems { 4 }; method ASSIGN-POS($i, $v) { @got.push: $i => $v } }
my $as = As.new;
$as[*-1] = 'x';
is-deeply @got, [3 => 'x'], 'ASSIGN-POS is given the position';

class De {
    method AT-POS($i) { }
    method elems { 5 }
    method EXISTS-POS($i) { $i == 4 }
    method DELETE-POS($i) { "d$i" }
}
my $de = De.new;
is $de[*-1]:delete, 'd4', ':delete';
is-deeply $de[*-2, *-1]:delete, ('d3', 'd4'), ':delete of a list';
ok $de[*-1]:exists, ':exists';

class K { method AT-KEY($k) { "v$k" } }
my $k = K.new;
is-deeply $k<x>:k, (), ':k without an EXISTS-KEY';
is-deeply $k<x y>:kv, (), ':kv of a slice without an EXISTS-KEY';
class E is K { method EXISTS-KEY($k) { $k eq 'x' } }
my $e = E.new;
is-deeply $e<x y>:k, ('x',), ':k asks EXISTS-KEY';
is-deeply $e<x>:p, (x => 'vx'), ':p asks EXISTS-KEY';
class Kh is Hash { method AT-KEY($k) { "v$k" } }
my $kh = Kh.new;
$kh<x> = 1;
is-deeply $kh<x y>:k, ('x',), ':k asks the EXISTS-KEY of a Hash subclass';

class O { method AT-POS($i) { "p$i" }; method elems { 5 }; method EXISTS-POS($i) { $i < 5 } }
my $o = O.new;
is-deeply $o[2..*], ('p2', 'p3', 'p4'), 'an open range reads while positions exist';
is-deeply $o[2^..*], ('p3', 'p4'), 'an open range without its start';
is-deeply $o[7..*], (), 'an open range past the end';
is-deeply $r[1..*], (), 'without EXISTS-POS only position 0 exists';
class Ar is Array {}
my $ar = Ar.new(1, 2, 3);
is-deeply $ar[1..*].List, (2, 3), 'an open range on an Array subclass';
is-deeply $ar[*-2, *-1].List, (2, 3), 'indices from the end on an Array subclass';
