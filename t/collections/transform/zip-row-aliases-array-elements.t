use Test;

plan 12;

# A plain `Z` / `zip` row holds the Array operands' element containers, as
# Rakudo's iterators hand them out, so a row element aliases `@a[i]`.

my @a = 1, 2;
my @b = 3, 4;

for flat @a Z @b <-> $x, $y { $x = 0 }
is-deeply @a, [0, 0], 'flat Z with <-> writes through';

@a = 1, 2;
for flat @a Z @b -> $x is rw, $y { $x = 0 }
is-deeply @a, [0, 0], 'flat Z with an is rw parameter writes through';

@a = 1, 2;
for @a Z @b -> ($x is rw, $y) { $x = 0 }
is-deeply @a, [0, 0], 'a destructured is rw row element writes through';

@a = 1, 2;
for @a Z @b -> $p { $p[0] = 7 }
is-deeply @a, [7, 7], 'assigning into a row element writes through';

@a = 1, 2;
for zip(@a, @b) -> $p { $p[0]++ }
is-deeply @a, [2, 3], 'zip() rows alias the elements too';

@a = 1, 2;
my @r = @a Z @b;
@r[0][0] = 9;
is-deeply @a, [9, 2], 'an Array of rows still holds the containers';

# Reading a zip is unchanged.
@a = 1, 2;
is (@a Z @b).raku, '((1, 3), (2, 4)).Seq', '.raku shows the values';
ok (@a Z @b).List eqv ((1, 3), (2, 4)), 'rows compare by value';
is-deeply (@a Z @b).map(*.sum).List, (4, 6), 'rows are read as values';
is-deeply (@a Z+ @b).List, (4, 6), 'Z+ is unchanged';

# A List operand has no containers to hand out.
throws-like { for (1, 2) Z @b -> $p { $p[0] = 0 } }, X::Assignment::RO,
    'a List operand row element stays read-only';

# A copy taken from the flattened zip is a new container.
@a = 1, 2;
my @c = (@a Z @b).flat;
@c[0] = 99;
is-deeply @a, [1, 2], 'assigning a flattened copy does not alias';
