use v6;
use Test;

# An assignment to an element answers the element's container, which shows a
# later write. A native array has no such container: it answers what was
# assigned, before the value was fitted into the array.

plan 6;

sub one($v, $label) { $v }

my uint8 @n;
my &binds = { @n[0] := my $z };
is one((@n[0] = -1), "a $(1 + 1)"), -1, 'a declared native array';
is @n[0], 255, '... holds the fitted value';

my @bound := array[uint16].new;
my $q = { @bound.push(3) };
is one((@bound[1] = -1), -1), -1, 'an array bound to a native one';
is @bound[1], 65535, '... holds the fitted value';

my @a;
is one((@a[0] = 1), (@a[0] = 5)), 5, 'an object array answers the container';
my @i := [1, 2];
is one((@i[0] = 1), (@i[0] = 5)), 5, 'a bound object array does';
