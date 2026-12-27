# `$_` bound to an element's container (`.map`, `.grep`, `for`): a read of it
# is the element's current value, a store goes through.
use Test;

plan 14;

my @a = 1, 2, 3;
my $kept = @a.sort;             # hands the elements out as containers
is-deeply @a.map({ $_ + 1 }).List, (2, 3, 4), 'map reads the value';
is-deeply @a.map({ [$_, $_] }).List, ([1, 1], [2, 2], [3, 3]), 'as list items';
is-deeply @a.grep({ $_ > 1 }).List, (2, 3), 'grep';
@a.map({ $_++; $_ }).eager;
is-deeply @a, [2, 3, 4], 'a step is stored and read back';
is-deeply @a.map({ $_ = $_ * 2; my $x = $_; $x }).List, (4, 6, 8), 'a store is read back';

my @n = [1, 2], [3, 4];
my $held = @n.reverse;
is-deeply @n.map({ .elems }).List, (2, 2), 'inner arrays';
is @n.map({ my @x = $_; @x.elems }).List, (1, 1).List, 'an element array is one item';
is-deeply @n.map({ $_[0] }).List, (1, 3), 'subscripted';
@n.map({ $_[1] = 9 }).eager;
is-deeply @n, [[1, 9], [3, 9]], 'a store through the subscript';

my @u; @u[2] = 5;
my $s = @u.reverse;
is-deeply @u.map({ $_.defined }).List, (False, False, True), 'a hole';
is-deeply @u.map({ $_ // 'none' }).List, ('none', 'none', 5), 'a hole read by value';

sub twice { my &b = { $_ * 2 }; @a.map(&b).List }
is-deeply twice(), (8, 12, 16), 'a block kept in a variable';
is-deeply @a.map({ with 7 { $_ } }).List, (7, 7, 7), 'an inner topic hides it';
my @seen;
for @a { my $before = $_; $_ += 1; @seen.push: ($before, $_) }
is-deeply @seen.List, ((4, 5), (6, 7), (8, 9)), 'for';
