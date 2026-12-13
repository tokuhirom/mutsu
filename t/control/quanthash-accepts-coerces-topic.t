use Test;

# `Setty.ACCEPTS(\other)` coerces the topic with `.Set` and compares;
# `Baggy`/`Mixy` use `.Bag`/`.Mix` (#21933). A Hash contributes its truthy
# keys (its weights for a Bag/Mix), a Pair likewise, a list its elements.

plan 14;

ok  {a => 1, b => 1} ~~ set(<a b>), 'Hash ~~ Set: truthy keys';
nok {a => 0}         ~~ set(<a>),   'Hash ~~ Set: a falsy value is not a key';
nok {a => 1}         ~~ set(<a b>), 'Hash ~~ Set: a missing key fails';
ok  {a => 2}         ~~ bag(<a a>), 'Hash ~~ Bag: values are weights';
nok {a => 1}         ~~ bag(<a a>), 'Hash ~~ Bag: a different weight fails';
ok  {a => 1}         ~~ mix(<a>),   'Hash ~~ Mix';
ok  (a => 1)         ~~ set(<a>),   'Pair ~~ Set';
ok  (a => 3)         ~~ bag(<a a a>), 'Pair ~~ Bag';
ok  [1, 1]           ~~ bag(1, 1),  'Array ~~ Bag counts elements';
nok [1]              ~~ bag(1, 1),  'Array ~~ Bag: a different count fails';
ok  (1, 2)           ~~ mix(1, 2),  'List ~~ Mix';

# The ProblemSolver shape: a Hash attribute grown with (|), checked against
# a Set of another hash's keys.
my %found = set();
%found = %found (|) 'var1';
my %vars = var1 => 1;
ok %found ~~ set(%vars.keys), 'a Hash grown with (|) matches the Set of keys';

nok {a => 1} ~~ set(),          'a non-empty Hash does not match the empty Set';
ok  {}       ~~ set(),          'an empty Hash matches the empty Set';
