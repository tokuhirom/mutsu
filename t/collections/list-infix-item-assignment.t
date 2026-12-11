use Test;

plan 8;

my $z;
$z = (1, 2) Z (3, 4);
is-deeply $z, (1, 2), 'zip binds looser than item assignment';

my $x;
$x = (1, 2) X (3, 4);
is-deeply $x, (1, 2), 'cross binds looser than item assignment';

my $m;
$m = (1, 2) Z+ (3, 4);
is-deeply $m, (1, 2), 'zip with an infix operand has the same precedence';

$z = (1, 2) Z (3, 4) Z (5, 6);
is-deeply $z, (1, 2), 'assignment reaches the left edge of a zip chain';

$z = ((1, 2) Z (3, 4));
is-deeply $z.List, ((1, 3), (2, 4)), 'parentheses put the zip inside the RHS';

my $declared = (1, 2) Z (3, 4);
is-deeply $declared, (1, 2), 'scalar declaration has the same precedence';
my $declared-chain = (1, 2) Z (3, 4) Z (5, 6);
is-deeply $declared-chain, (1, 2), 'a declaration also reaches the left edge of the chain';

my @array;
@array = (1, 2) Z (3, 4);
is-deeply @array, [(1, 3), (2, 4)], 'list assignment still takes the complete zip';
