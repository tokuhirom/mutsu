use Test;

# A Capture's positional subscript reads its positional arguments, for every
# subscript shape, not only a single Int (#20525).

plan 11;

my $c = \(1, 2, 3, :a(4));
is $c[*-1], 3, 'a WhateverCode index';
is $c[1..2], (2, 3), 'a Range slice';
is $c[*], (1, 2, 3), 'a Whatever slice';
is $c[0, 2], (1, 3), 'a list slice';
is $c[1], 2, 'a single Int index';
my $i = -1;
isa-ok $c[$i], Failure, 'a negative index is a Failure';
is-deeply $c[5], Nil, 'an index past the end is Nil';
is $c<a>, 4, 'a named key';
cmp-ok $c[], '===', $c, 'a zen slice is the Capture itself';

sub last-arg(|c) { c.[* - 1] }
is-deeply last-arg('own', [1, 2]), [1, 2], 'c.[* - 1] in a |c routine';
sub take-list(@a) { @a.elems }
sub pass-last(|c) { take-list(c.[* - 1]) }
is pass-last('own', [1, 2, 3]), 3, 'the last argument binds to an @ parameter';
