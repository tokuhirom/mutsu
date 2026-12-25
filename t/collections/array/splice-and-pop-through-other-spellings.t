use v6;
use Test;

# A lone Range handed to `splice` in its variable is spliced in element by
# element, and `&pop` and `&shift` refuse a shaped array as the calls do.

plan 8;

my $range = ^3;
my @a = ^6;
@a.splice(5, 1, |($range,));
is-deeply @a, [0, 1, 2, 3, 4, 0, 1, 2], 'a variable in a spread list';
@a = ^6;
splice(@a, 5, 1, |($range,));
is-deeply @a, [0, 1, 2, 3, 4, 0, 1, 2], 'the sub does the same';
@a = ^6;
@a.splice(5, 1, |($range, 8));
is-deeply @a, [0, 1, 2, 3, 4, ^3, 8], 'beside another value it is one element';
my @shaped[2;2] = (1, 2), (3, 4);
for <pop shift> {
    my &routine = &::($_);
    throws-like { routine(@shaped) }, X::IllegalOnFixedDimensionArray, operation => $_,
        "&$_ on a shaped array";
}
is-deeply @shaped.values.List, (1, 2, 3, 4), 'which stays as it is';
my @plain = 1, 2, 3;
my &pop-it = &pop;
is pop-it(@plain), 3, 'a plain array gives its last element';
is-deeply @plain, [1, 2], 'and loses it';
