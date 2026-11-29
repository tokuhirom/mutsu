use Test;

# `my @e = @a.grep(...)` copies the matched values, so the grep need not
# alias its matches to @a's slots. What a program can see must not change:
# the copy owns its values, and the callback's own writes still reach @a.

plan 11;

my @a = 1..10;
my @e = @a.grep(* %% 2);
is-deeply @e, [2, 4, 6, 8, 10], 'the matched values';
@e[0] = 100;
is @a[1], 2, 'writing the copy leaves the source alone';
@a[3] = 40;
is @e[1], 4, 'writing the source leaves the copy alone';

my @b = 1..6;
my @f = @b.grep({ $_++; $_ %% 2 });
is-deeply @b, [2, 3, 4, 5, 6, 7], "the callback's writes reach the source";
is-deeply @f, [2, 4, 6], 'and the copy holds the written values';

my @c = 1..4;
$_ *= 10 for @c.grep(* > 2);
is-deeply @c, [1, 2, 30, 40], 'a loop over the grep still writes through';

my @d = 1..5;
my $s = @d.grep(* > 3).cache;
my @g = $s.list;
is-deeply @g, [4, 5], 'a grep held elsewhere is copied too';
$_ = 0 for $s.list;
is-deeply @d, [1, 2, 3, 0, 0], 'and still aliases the source for its other holder';

my @w = 1..5;
my @x = @w.grep(* > 3);
my $u = @w.grep(* > 3);
$_ = 0 for $u.list;
is-deeply @w, [1, 2, 3, 0, 0], 'a later grep over the same source still aliases';

my @k = 1..10;
my %h = @k.grep(* > 8).map({ $_ => 1 });
is-deeply %h.keys.sort.List, ('10', '9'), 'a hash assignment';

my @holes;
@holes[0] = 1; @holes[2] = 3;
my @h = @holes.grep(*.defined);
is-deeply @h, [1, 3], 'a source with a hole';
