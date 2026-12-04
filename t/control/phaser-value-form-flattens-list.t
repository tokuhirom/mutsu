use v6;
use Test;

# A value-form phaser yields its body's value, not a Scalar holding it: a
# list it produces flattens into an array it is assigned to (#20216). The
# lifted CHECK and INIT forms read their value through a temporary, which
# itemized it.

plan 8;

my @check = CHECK (1, 2, 3);
is-deeply @check, [1, 2, 3], 'CHECK: a list flattens into the array';

my @init = INIT (1, 2, 3);
is-deeply @init, [1, 2, 3], 'INIT: a list flattens into the array';

my @begin = BEGIN (1, 2, 3);
is-deeply @begin, [1, 2, 3], 'BEGIN: a list flattens into the array';

my @nested = CHECK [1, 2];
is-deeply @nested, [1, 2], 'CHECK: an Array flattens too';

my $item = CHECK (1, 2, 3);
is $item.raku, '$(1, 2, 3)', 'CHECK: a scalar gets the list itemized';

my %h = CHECK (a => 1, b => 2);
is-deeply %h, %(a => 1, b => 2), 'CHECK: pairs fill a hash';

sub f { my @inner = CHECK (4, 5); @inner }
is-deeply f(), [4, 5], 'CHECK inside a routine flattens';

is (CHECK (1, 2, 3)).elems, 3, 'the value is the list itself';
