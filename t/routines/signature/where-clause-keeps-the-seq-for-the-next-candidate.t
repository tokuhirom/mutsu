use v6;
use Test;

# An `@` parameter binds a Seq through its cached list, so a `where` clause that
# reads it does not use the Seq up: the next candidate, and the caller, still
# have it (Data::TypeSystem's `has-homogeneous-shape`).

plan 7;

multi f(@l where { .all ~~ Pair }) { 'pairs' }
multi f($l) { $l.map(* + 1) }

my $s = (1, 2).map(* + 1);
is-deeply f($s).List, (3, 4), 'the next candidate reads the Seq';
is-deeply $s.List, (2, 3), 'and so does the caller';

multi g(@l where { .all ~~ Pair }) { 'pairs' }
multi g($l) { $l.iterator.pull-one }
my $t = (1, 2).map(* + 1);
is g($t), 2, 'the next candidate takes the iterator';

class C {
    multi method m(@l where { .all ~~ Pair }) { 'pairs' }
    multi method m($l) { $l.List }
}
is-deeply C.m((1, 2).map(* + 1)), (2, 3), 'a multi method';

multi h(@l where { .elems == 2 }) { @l.elems ~ ' of ' ~ @l.join(',') }
multi h($l) { 'other' }
is h((1, 2).map(* + 1)), '2 of 2,3', 'the candidate that matches reads it too';

multi shape($l) { so $l[*].&{ $_».elems.all == $_[0].elems } }
multi shape(@l where $_.all ~~ Pair) { shape(@l.map({ .values })) }
ok shape(((a => { x => 1, y => 2 }), (b => { x => 3, y => 4 }))), 'the shape of a list of pairs';

multi k(@l where { @l ~~ List }) { 'a List' }
multi k($l) { 'a ' ~ $l.^name }
is k((1, 2).map(* + 1)), 'a List', 'the clause sees the list';
