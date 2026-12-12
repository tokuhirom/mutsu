use Test;

# A Slip the duckmap block returns flattens into the result list, as in
# `map` (ENIGMA::Machine counts plugboard ends with `@pairs.duckmap(|*)`).

plan 4;

is-deeply [[0, 1], [2, 3]].duckmap(-> $x { |$x }), [0, 1, 2, 3], 'Array: slips flatten';
is-deeply (1, 2).duckmap({ slip($_, $_) }), (1, 1, 2, 2), 'List: slips flatten';

my @p = [0, 1], [2, 3], [1, 4];
is (bag @p.duckmap(|*)) (-) (set @p.duckmap(|*)), bag(1), 'the repeated end survives Bag (-) Set';

is-deeply [1, [2, 3]].duckmap(-> Int $x { $x * 10 }), [10, [20, 30]], 'a non-Slip result is kept as is';
