use Test;

# An aggregate entry of `OUR::` that an assignment makes is a Scalar: it holds
# the Array as one item (#24603).

plan 3;

my $n = '@entry';
my $v = [1, 2];
OUR::{$n} = $v;
is OUR::{$n}.elems, 2, 'an entry named by a variable keeps the array';
is-deeply OUR::{$n}[1], 2, '... and its elements';
OUR::<@other> = [3, 4, 5];
is OUR::<@other>.elems, 3, 'and one named by a literal';
