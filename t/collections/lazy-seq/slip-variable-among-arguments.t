use v6;
use Test;

# A variable holding a Slip gives a list routine its elements, whichever way
# the routine around the call reads the variable.

plan 4;

my $s = slip(1, 2);
is slip($s, 4).elems, 3, 'in the mainline';

my &block = { slip($s, 4) };
is block().elems, 3, 'in a block';

sub named() is rw { $s = $s; my $t = slip($s, 4); $t }
is named().elems, 3, 'in an rw routine that writes it';

my $t = slip(1, 2);
my $u;
my &assigns = { $u = slip($t, 4) };
assigns();
is $u.elems, 3, 'in the assignment that ends a block';
