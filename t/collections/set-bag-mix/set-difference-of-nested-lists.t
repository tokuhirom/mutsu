use Test;

# `(-)` takes the items of the list on its right from a Set: a nested list is
# one element there, which the other set operators flatten.

plan 27;

my $flat = (1, 2, 3);
my $nested = (1, (2, 3));

is-deeply $flat (-) $nested, set(2, 3), 'a nested list is one element';
is-deeply $flat ∖ $nested, set(2, 3), 'the other spelling';
is-deeply [1, 2, 3] (-) $nested, set(2, 3), 'an Array on the left';
is-deeply (1..3) (-) $nested, set(2, 3), 'a Range on the left';
is-deeply set(1, 2, 3) (-) $nested, set(2, 3), 'a Set on the left';
is-deeply $flat (-) (1, (2, 3)).Seq, set(2, 3), 'a Seq on the right';
is-deeply $flat (-) [1, (2, 3)], set(2, 3), 'an Array on the right';
is-deeply $flat (-) (1, 2..3), set(2, 3), 'a Range in the list';
is-deeply $flat (-) ((2, 3),), set(1, 2, 3), 'nothing but a nested list';
is-deeply 1 (-) ((1,),), set(1), 'one value on the left';
is-deeply $flat (-) (1, set(2, 3)), set(2, 3), 'a Set in the list';
is-deeply <a b> (-) ('b', {a => 1}), set('a'), 'a Hash in the list';

is-deeply $flat (-) (1, |(2, 3)), set(), 'a list slipped in';
is-deeply $nested (-) $flat, set(), 'the left side is flattened';
is-deeply <a b> (-) (a => 1, b => 0), set('b'), 'a Pair selects its key';
is-deeply <a b> (-) {a => 1}, set('b'), 'a Hash by itself';
is-deeply $flat (-) 2, set(1, 3), 'one value on the right';

is-deeply bag(1, 2, 3) (-) $nested, bag(), 'a Bag takes the nested elements';
is-deeply mix(1, 2, 3) (-) $nested, mix(), 'a Mix too';
is-deeply $flat (-) $nested (-) (5,), set(), 'three operands are flattened';
is-deeply $flat (|) $nested, set(1, 2, 3), '(|) flattens';
is-deeply $flat (&) $nested, set(1, 2, 3), '(&) flattens';

is-deeply infix:<(-)>($flat, $nested), set(2, 3), 'called by name';
is-deeply ([(-)] $flat, $nested), set(2, 3), 'a reduction';
is-deeply $nested R(-) $flat, set(2, 3), 'reversed';
my $assigned = $flat;
$assigned (-)= $nested;
is-deeply $assigned, set(2, 3), 'assigned';
is-deeply (($flat,) X(-) ($nested,)).List, (set(),), 'a row of X is flattened';
