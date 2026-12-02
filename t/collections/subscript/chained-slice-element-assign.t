use Test;

# #19890: assigning through a slice indexed again (`$n[0..0][0] = 6`) writes
# the element the slice hands out: the second subscript picks an element of
# the slice, so the store is the single-level `$n[keys[i]] = v`.
plan 7;

my $q = 1;
my $n = ($q, 2);
$n[0..0][0] = 6;
is $q, 6, 'a Range slice of a List writes the container it holds';

my $t = 1;
my $o = ($t, 2);
$o[0, 1][0] = 9;
is $t, 9, 'so does a list slice';

my @a = 1, 2, 3;
@a[0..1][1] = 7;
is @a, [1, 7, 3], 'an Array Range slice indexed again stores that element';

my @b = 1, 2, 3;
my @k = 0, 2;
@b[@k][1] = 8;
is @b, [1, 2, 8], 'a slice by an array of indices';

my @c = 1, 2, 3;
@c[(0, 1)][1] = 9;
is @c, [1, 9, 3], 'a parenthesized list slice';

my %h = a => 1, b => 2;
%h<a b>[1] = 5;
is %h<b>, 5, 'a hash slice indexed positionally stores the selected value';

my @d;
@d[3][5] = 4;
is @d[3][5], 4, 'a plain two-level store is unchanged';
