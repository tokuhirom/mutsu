use v6.d;
use Test;

# The rows given to a shaped array may be elements that something took a
# reference to (Data::TypeSystem).

plan 6;

sub touch($l) { so $l[*].&{ $_[0].elems } }

my @a = [1, 2], [3, 4];
touch(@a);
my @b[2;2] = @a;
is @b[1;0], 3, 'after a block was called with the slice';

my @c = [1, 2], [3, 4];
my $row := @c[0];
my @d[2;2] = @c;
is @d[0;1], 2, 'after an element was bound';
@d[0;1] = 9;
is @c[0][1], 2, 'the shaped array has its own elements';

my @e = [1, 2], [3, 4];
my @r := @e[1];
my @f[2;2] = @e;
is @f[1;1], 4, 'after a row was bound';

throws-like { my @x = 1, 2; my $y := @x[0]; my @z[2;2] = @x }, Exception,
    'an element that is no row is refused';
throws-like { my @x = [1, 2, 3], [4, 5, 6]; my $y := @x[0]; my @z[2;2] = @x }, Exception,
    'a row that is too long';
