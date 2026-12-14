use Test;

# A `for @a` loop iterates, and aliases, the array it started with: a body
# that rebinds `@a` mid-loop does not make the remaining iterations alias the
# new array's elements (#22125).

plan 4;

my @c = 1, 2, 3; my @d = 4, 5, 6;
for @c { if $_ == 1 { @c := @d }; $_ += 100 }
is-deeply @c, [4, 5, 6], 'the rebound name holds the new array, untouched';
is-deeply @d, [4, 5, 6], 'the new array is not aliased by the loop';

my @e = 1, 2, 3; my @f = 7, 8, 9; my @seen;
for @e { @e := @f if $_ == 1; @seen.push($_) }
is-deeply @seen, [1, 2, 3], 'the loop keeps iterating the original elements';

my @g = 1, 2, 3;
for @g { @g[2] = 50 if $_ == 1; $_ += 1 }
is-deeply @g, [2, 3, 51], 'an element store into the same array is still seen';
