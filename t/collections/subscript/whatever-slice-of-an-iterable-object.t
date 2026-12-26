use v6;
use Test;

# `$object[*]` is what the object iterates; a slice cannot be bound.
plan 15;

class Pairwise does Iterable { method iterator { (1, 2).iterator } }
my $i = Pairwise.new;
is-deeply $i[*], (1, 2), 'an Iterable object';
is-deeply Pairwise.new[*], (1, 2), '... that no variable holds';
my ($a, $b) = $i[*];
is $b, 2, '... in an assignment';

class Indexed does Positional does Iterable {
    method AT-POS($i) { $i * 2 }
    method elems { 3 }
    method iterator { (7, 8).iterator }
}
my $x = Indexed.new;
is-deeply $x[*], (7, 8), 'its iterator goes before AT-POS';

class Listed { method list { (3, 4) } }
is-deeply Listed.new[*], (3, 4), 'an object with its own list';
class Plain { }
is Plain.new[*].elems, 1, 'any other object is one element';

is-deeply Supply.from-list(1, 2)[*], (1, 2), 'a Supply';
is-deeply supply { emit 1; emit 2 }[*], (1, 2), '... of a block';
class H is Hash { }
my $h = H.new; $h<a> = 1;
is-deeply $h[*], (a => 1,), 'an object made from Hash';
"abc" ~~ /(.)(.)/;
is $/[*].map(~*).join('|'), 'a|b', 'a Match';

my @a = 1, 2;
my %h = a => 1;
throws-like { @a[*] := 5 }, X::Bind::Slice, 'binding to all of an array';
throws-like { %h{*} := 5 }, X::Bind::Slice, 'binding to all of a hash';

my %s is SetHash = 1, 2;
%s[0] = 5;
is-deeply %s.keys.List, (5,), 'index 0 of a SetHash is the variable';
throws-like { %s[1] = 5 }, X::OutOfRange, '... and there is no index 1';
my %b is BagHash = 1, 2;
%b[0] = 'x';
is-deeply %b.keys.List, ('x',), 'index 0 of a BagHash';
