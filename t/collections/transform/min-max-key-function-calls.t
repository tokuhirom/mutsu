use v6;
use Test;

# A one-argument `by` of min and max is a key function: it is called once for
# each value, in the order of the values.

plan 10;

my @seen;
my &key = { @seen.push($_); -$_ };

is <3 1 2>.min(&key), 3, '.min(&key)';
is @seen.join(' '), '3 1 2', '... calls it once for each value';
@seen = ();
is <3 1 2>.max(&key), 1, '.max(&key)';
is @seen.join(' '), '3 1 2', '... calls it once for each value';
@seen = ();
is min(3, 1, 2, :by(&key)), 3, 'min(:by)';
is @seen.join(' '), '3 1 2', '... calls it once for each value';
@seen = ();
is max(3, 1, 2, :by(&key)), 1, 'max(:by)';
is @seen.join(' '), '3 1 2', '... calls it once for each value';

is <bb a ccc>.max(*.chars), 'ccc', 'a WhateverCode';
is <bb a ccc>.min({ $^b.chars <=> $^a.chars }), 'ccc', 'a two-argument by still compares';
