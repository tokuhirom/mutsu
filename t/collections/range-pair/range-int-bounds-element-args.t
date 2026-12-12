use Test;

# `Range.int-bounds($from is rw, $to is rw)` writes into array and hash
# element arguments, as into variables (#20855).

plan 8;

my @arr = 0, 0;
ok (4..6).int-bounds(@arr[0], @arr[1]), 'answers True';
is-deeply @arr, [4, 6], 'array elements receive the bounds';

my %h = a => 0, b => 0;
(1..^5).int-bounds(%h<a>, %h<b>);
is-deeply (%h<a>, %h<b>), (1, 4), 'hash elements receive the bounds';

my ($x, $y);
(2..3).int-bounds($x, $y);
is-deeply ($x, $y), (2, 3), 'variables still receive the bounds';

my @m = 0, 0;
my $z;
(7..9).int-bounds(@m[1], $z);
is-deeply (@m, $z), ([0, 7], 9), 'an element and a variable mixed';

my @e = 0, 0;
nok (1.5..3).int-bounds(@e[0], @e[1]), 'a Range without integer bounds answers False';
is-deeply @e, [0, 0], 'and leaves the elements alone';

my @v = 1, 2;
is-deeply (3..4).int-bounds, (3, 4), 'the zero-argument form is unaffected';
