use v6;
use Test;

# A one-argument Array assignment keeps an itemized value whole: a
# `$`-held Slip is one element, as an itemized Array is (#20025). A bare Slip,
# and a `$`-held one among several items, still flatten.

plan 10;

my $x = slip(1, 2);

my @a = $x;
is @a.elems, 1, 'my @a = $x keeps a $-held Slip as one element';
is @a.raku, '[slip(1, 2),]', 'rendered like rakudo';
isa-ok @a[0], Slip, 'the element is the Slip';

my @b;
@b = $x;
is @b.raku, '[slip(1, 2),]', 'so does an assignment to an existing Array';

my @c = ($x);
is @c.raku, '[slip(1, 2),]', 'and a parenthesized one';

my @d = $x,;
is-deeply @d, [1, 2], 'a list of it flattens';
my @e = 0, $x;
is-deeply @e, [0, 1, 2], 'so does a list with another item';
my @f = slip(1, 2);
is-deeply @f, [1, 2], 'a bare Slip flattens';

my @seen;
for @a -> $v { @seen.push: $v.raku }
is-deeply @seen, ['$(slip(1, 2))'], 'iterating sees the one element';
is (@a, 9).flat.elems, 2, 'which stays one element under flat';
