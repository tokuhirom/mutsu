use Test;

# A slice by a WhateverCode range (`@a[0..*-2]`) handed to a method is the
# List of the selected elements' own cells, as a literal range's slice is:
# `.map({ $_ = ... })` writes through to the array
# (Algorithm::GooglePolylineEncoding's `@chunks[0..*-2].map({ $_ = $_ +| 0x20 })`).

plan 4;

my @a = 1, 2, 3, 4;
@a[0..*-2].map({ $_ = $_ + 10 });
is-deeply @a, [11, 12, 13, 4], 'a sunk map over @a[0..*-2] writes through';

my @b = 1, 2, 3;
@b[0..^*-1].map({ $_ = 9 }).eager;
is-deeply @b, [9, 9, 3], '@a[0..^*-1] too';

my @c = 1, 2, 3;
@c[*-2..*-1].map({ $_ *= 2 });
is-deeply @c, [1, 4, 6], 'a range with both ends from the end';

my @d = 1, 2, 3;
is-deeply @d[0..*-2].map(* + 1).List, (2, 3), 'reading through it is unchanged';
