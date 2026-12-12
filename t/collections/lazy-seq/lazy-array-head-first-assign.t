use Test;

# Assignment through `.head` / `.first(...)` on a lazy Array reifies as far as
# it needs and writes the element in the live array; `.tail` refuses, since a
# lazy Array has no end (#21183). Expected answers are rakudo 2026.11's.

plan 6;

my @l = (1..*);
@l.head = 5;
is-deeply @l[0..2], (5, 2, 3), '.head = on a lazy Array writes the first element';

my @m = (1..*);
@m.first(* > 3) = 0;
is-deeply @m[0..4], (1, 2, 3, 0, 5), '.first(...) = on a lazy Array writes the match';

my @e = 1..3;
@e.head = 7;
is-deeply @e, [7, 2, 3], '.head = on an eager Array';

my @f = 1, 2, 3;
@f.first(* > 1) = 8;
is-deeply @f, [1, 8, 3], '.first(...) = on an eager Array';

my @t = (1..*);
throws-like { @t.tail = 3 }, X::Cannot::Lazy, '.tail = on a lazy Array refuses';
is-deeply @t[0..2], (1, 2, 3), '... and writes nothing';
