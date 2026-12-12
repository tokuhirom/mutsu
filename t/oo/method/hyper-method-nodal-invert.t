use Test;

# `invert` is a nodal method in rakudo: a hyper call of it on an Array maps
# the nodes into a List (not an Array), so `flat` flattens the Seqs it gives
# (#21272, Hash::MultiValue's `.all-antipairs`).

plan 6;

my @p = (a => 1), (b => 2);
is (@p».invert).raku, '((1 => "a",).Seq, (2 => "b",).Seq)', '».invert is a List of Seqs';
is (@p».invert).WHAT.raku, 'List', 'its type is List';
is (flat @p».invert).raku, '(1 => "a", 2 => "b").Seq', 'flat flattens the Seqs';
is (@p».invert».head).raku, '(1 => "a", 2 => "b")', 'a chained nodal call';

my @a = 1, 2;
is (@a».succ).WHAT.raku, 'Array', 'a non-nodal method still gives an Array';
is (@a».serial).raku, '(1, 2)', 'serial is nodal too';
