use Test;

# Any's list-derived methods inspect a user instance's list before a pure
# receiver-shape row can answer it. The instance's own method still wins.
plan 16;

class Listy { method list { (10, 20, 30, 40) } }
my $v = Listy.new;

is $v.elems, 4, 'elems reads the user list';
is-deeply $v.keys.Array, [0, 1, 2, 3], 'keys reads the user list';
is-deeply $v.values.Array, [10, 20, 30, 40], 'values reads the user list';
is-deeply $v.kv.Array, [0, 10, 1, 20, 2, 30, 3, 40], 'kv reads the user list';
is-deeply $v.pairs.map(*.key).Array, [0, 1, 2, 3], 'pairs reads the user list';
is-deeply $v.antipairs.map(*.key).Array, [10, 20, 30, 40], 'antipairs reads the user list';
is-deeply (99, $v.Slip).Array, [99, 10, 20, 30, 40], 'Slip reads the user list';
is-deeply $v.Seq.Array, [10, 20, 30, 40], 'Seq reads the user list';
is-deeply $v.Array, [10, 20, 30, 40], 'Array reads the user list';
is-deeply $v.List.Array, [10, 20, 30, 40], 'List reads the user list';
is-deeply $v.flat.Array, [10, 20, 30, 40], 'flat reads the user list';
is $v.hash.elems, 2, 'hash reads pairs from the user list';

class Own is Listy { method kv { ('own',) } }
is Own.new.kv[0], 'own', 'a user method overrides the Any row';

class Pull does Iterator {
    has $.n is rw = 0;
    method pull-one { $!n < 2 ?? $!n++ !! IterationEnd }
}
class Source does Iterable { method iterator { Pull.new } }
is-deeply (Source.new, 9).flat.Array, [0, 1, 9],
    'flat expands an Iterable element before the pure row';
is-deeply (Source.new, 9).Seq.flat.Array, [0, 1, 9],
    'flat expands an Iterable element in a Seq';
is-deeply (10, 20).Seq.flat.Array, [10, 20],
    'flat keeps an ordinary Seq available to its own row';
