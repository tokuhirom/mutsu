use Test;

# `[|]`, `[&]` and `[^]` hand the operator the whole list (#23703).

plan 11;

is ([|] 1, 2, 3).raku, 'any(1, 2, 3)', '[|] of three';
is ([&] 1, 2, 3).raku, 'all(1, 2, 3)', '[&] of three';
is ([^] 1, 2, 3).raku, 'one(1, 2, 3)', '[^] of three';
is ([^] 1..5).raku, 'one(1, 2, 3, 4, 5)', '[^] of a Range';
is ([|] 1, 2).raku, 'any(1, 2)', 'two values';
is ([|] 5,).raku, 'any(5)', 'one value';

my @a = True, True, True;
nok so([^] @a), 'three true values are not one';
ok so([^] False, True, False), 'one true value is';
ok 3 == ([|] 1, 2, 3), 'a comparison with any';
nok 3 == ([&] 3, 3, 4), 'a comparison with all';

is ([\|] 1, 2, 3).map(*.raku).join(' '), 'any(1) any(1, 2) any(1, 2, 3)', 'the triangle form';
