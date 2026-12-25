use Test;

# Routine forms called with no value, counts written as strings, and an endless
# list held by a container.

plan 14;

my @none;
is pick(5, |@none).elems, 0, 'pick from no value';
is roll(3, |@none).elems, 0, 'roll from no value';
is-deeply pick(2, 1).List, (1,), 'pick from one value';
is-deeply first(* > 1, |@none), Nil, 'first among no value';
is-deeply first(4..6), Nil, 'first with a matcher alone';
is-deeply first(4..6, 1, 5), 5, 'first with values';

is-deeply (1, 2, 3).head("2").List, (1, 2), '.head of a string count';
is-deeply <a b c>.tail("2").List, <b c>, '.tail';
is-deeply <a b c>.skip("1").List, <b c>, '.skip';

my $endless = 0..*;
throws-like { %().classify-list({ $_ }, $endless) }, X::Cannot::Lazy, 'classify-list of an endless range in a scalar';
throws-like { %().categorize-list({ $_ }, $endless) }, X::Cannot::Lazy, 'categorize-list';
throws-like { %().classify-list({ $_ }, 1..Inf) }, X::Cannot::Lazy, 'a bare one';
my @lists = 0..*, (1..3);
throws-like { %().classify-list({ $_ }, @lists[0]) }, X::Cannot::Lazy, 'one in an array element';
is-deeply %().classify-list(* %% 2, @lists[1]), { False => [1, 3], True => [2] }.Hash,
    'a list that ends is classified';
