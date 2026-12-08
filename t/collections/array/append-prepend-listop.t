use Test;

# `append` / `prepend` are list operators like `push` / `unshift`, also in
# expression position (MinG's `$<l> ?? append $<l>.made, $x !! [...]`, found by
# the REA-only ecosystem sweep).

plan 5;

my @a;
is-deeply (append @a, 3, 4), [3, 4], 'append in parens takes the whole list';
my @b = 9;
is-deeply (prepend @b, 3, 4), [3, 4, 9], 'prepend in parens takes the whole list';
my @c;
is-deeply (1 ?? append @c, 5 !! [2]), [5], 'append as a ternary branch';
my @d;
my $r = prepend @d, 1, 2;
is-deeply $r, [1, 2], 'prepend on the right of an assignment';
my @e;
append @e, (1, 2);
is-deeply @e, [1, 2], 'statement-level append flattens its argument';
