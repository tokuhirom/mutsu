use Test;

# ADR-19760: an infinite sequence, pipe or `|(...)` slip assigned to an `@`
# variable is stored into the array itself, which keeps its identity.
plan 12;

my @a = 1, 2;
my $which = @a.WHICH;
@a = 1, 2, 4 ... *;
is @a.WHICH, $which, 'the array keeps its identity';
ok @a.is-lazy, 'it is lazy';
is @a[^5], (1, 2, 4, 8, 16), 'indexes on demand';
@a[2] = 99;
is @a[^5], (1, 2, 99, 8, 16), 'an overwritten element does not reseed the sequence';

my @f = 1, 1, * + * ... *;
is @f[^7], (1, 1, 2, 3, 5, 8, 13), 'a closure sequence';
is (@f ... 8), (1, 1, 2, 3, 5, 8), 'the array seeds a ... sequence lazily';

my @m = (1..*).map(* * 3);
is @m.head(3), (3, 6, 9), 'a lazy map pipe';

my @p = 0, |(1 ... *);
is @p[^4], (0, 1, 2, 3), 'a slipped infinite tail';

my @e = 1, { last if $_ >= 5; $_ + 1 } ... *;
is-deeply @e.eager, [1, 2, 3, 4, 5], '.eager reifies a self-ending generator';
nok @e.is-lazy, 'which is no longer lazy';
is @e.gist, '[1 2 3 4 5]', 'and renders its elements';

is ((1..*).map(* * 2) ... 10), (2, 4, 6, 8, 10), 'an infinite pipe seeds a ... sequence';
