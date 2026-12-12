use v6;
use Test;

# A role's `AT-POS` mixed onto an Array owns its positional subscripts, as a
# role's `AT-KEY` owns a Hash's (#21304).

plan 7;

role Rev { method AT-POS(::?ROLE:D: \i) { nextwith(2 - i) } }

my @a = 1, 2, 3;
@a does Rev;
is @a[0], 3, 'does: an Int subscript calls the role AT-POS';
is-deeply @a[0, 1], (3, 2), 'does: a list slice calls it per index';
is-deeply @a[0..1], (3, 2), 'does: a Range slice calls it per index';
is @a.elems, 3, '...and the array keeps its elements';

my @b = 1, 2, 3;
my $m = @b but Rev;
is $m[0], 3, 'but: an Int subscript calls the role AT-POS';

role Dbl { method AT-POS(\i) { callsame() * 2 } }
my @c = 5, 6;
@c does Dbl;
is @c[1], 12, 'callsame reaches the built-in AT-POS';

my @d = 1, 2, 3;
@d does role { method foo { 42 } };
is @d[0], 1, 'a role without AT-POS leaves subscripts alone';
