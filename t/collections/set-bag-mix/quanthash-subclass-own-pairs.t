use Test;

# `list` of a Set, Bag or Mix is written on `pairs`, and `List` and `Array` on
# `list`, so a subclass that overrides one changes the others (#23636).

plan 10;

class B is Bag { method pairs { (a => 9,) } }
my $b = B.new('x');
is-deeply $b.list, (:a(9),), 'Bag.list';
is-deeply $b.List, (:a(9),), 'Bag.List';
is-deeply $b.Array, [:a(9),], 'Bag.Array';
is-deeply @$b.List, (:a(9),), '`@$b`';
my @stored = $b.list;
is-deeply @stored, [:a(9),], 'stored in an array';
is-deeply $b.kv.List, ('x', 1), '`kv` reads the elements';

class S is Set { method pairs { (a => 9,) } }
is-deeply S.new('x').list, (:a(9),), 'Set.list';
class M is MixHash { method pairs { (a => 9,) } }
is-deeply M.new('x').list, (:a(9),), 'MixHash.list';

class L is Bag { method list { (1, 2) } }
is-deeply L.new('x').List, (1, 2), '`List` reads an own `list`';
is-deeply L.new('x').Array, [1, 2], 'and so does `Array`';
