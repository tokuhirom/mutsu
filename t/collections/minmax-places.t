use Test;

# `.min`/`.max` with `:k`, `:v`, `:kv` or `:p` answer every place that holds the
# extremum. The places of an associative are its keys, and its values are what
# is compared.

plan 24;

my %h = a => 1, b => 2, c => 0;
is-deeply %h.min(:k).List, ('c',), 'a hash answers the key of its smallest value';
is-deeply %h.max(:k).List, ('b',), '... and of its largest';
is-deeply %h.max(:kv).List, ('b', 2), '... with the value';
is-deeply %h.max(:v).List, (2,), '... the value alone';
is-deeply %h.min(:p).List, (c => 0,), '... or as a Pair';
is-deeply %h.max(-*, :k).List, ('c',), 'the block gets the value';

my %t = a => 3, b => -3, c => 1;
is-deeply %t.max(*.abs, :k).sort.List, <a b>, 'every key that ties';

is-deeply <a a b>.Bag.max(:k).List, ('a',), 'a Bag answers its key';
is-deeply <a a b>.Bag.min(:kv).List, ('b', 1), '... and weight';
is-deeply (a => 1, b => 1.5).Mix.max(:k).List, ('b',), 'a Mix';
is-deeply <a b>.Set.max(:k).sort.List, <a b>, 'the elements of a Set all tie';
is-deeply (a => 3).min(:k).List, ('a',), 'a Pair answers its key';
is-deeply (a => 3).max(:kv).List, ('a', 3), '... and value';
my %o{Int} = 5 => 1, 6 => 2;
is-deeply %o.max(:k).List, (6,), 'the key of an object hash keeps its type';

is-deeply (-3, 3, 1).max(*.abs, :k).List, (0, 1), 'elements that tie under the block';
is-deeply (-3, 3, 1).max(*.abs, :kv).List, (0, -3, 1, 3), '... with their values';
is-deeply (3, 1, 3).min({ $^b <=> $^a }, :k).List, (0, 2), 'a comparator';
is-deeply (Any, 1, Int, 2).min(:k).List, (1,), 'undefined elements keep their place';
is-deeply ().max(:k).List, (), 'nothing has no place';

my $calls = 0;
(5, 6, 7).max({ $calls++; $_ }, :k);
is $calls, 3, 'the block runs once per element';

is-deeply (3, 1).max(:v, :kv).List, (3,), ':v before :kv';
is-deeply (3, 1).max(:kv, :k).List, (0,), ':k before :kv';
is-deeply max(3, 1, 3, :kv).List, (0, 3, 2, 3), 'the sub form';
is-deeply min(:by(-*), 3, 1, :k).List, (0,), '... with :by';
