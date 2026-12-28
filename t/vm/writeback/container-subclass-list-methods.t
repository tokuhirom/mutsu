use Test;

# Objects of a class derived from Hash, Array, List, Int or Str in the list
# methods of Any (#25250).

plan 41;

class H is Hash { }
class A is Array { }
class L is List { }

{
    my $o = H.new((a => 1, b => 2));
    is $o.head(2).elems, 2, '.head of an `is Hash` object reads its pairs';
    is $o.tail(2).elems, 2, '.tail';
    is $o.reverse.elems, 2, '.reverse';
    is $o.eager.elems, 2, '.eager';
    is $o.cache.elems, 2, '.cache';
    is $o.batch(2).head.elems, 2, '.batch';
    is $o.permutations.elems, 2, '.permutations';
    is $o.combinations(2).elems, 1, '.combinations';
    is $o.pairup.elems, 2, '.pairup';
    is $o.toggle({ True }).elems, 2, '.toggle';
    is $o.end, 1, '.end';
    is elems($o), 2, 'elems()';
    dies-ok { sum($o) }, 'sum() asks a pair for its number';
    for <deepmap duckmap nodemap> -> $method {
        my $mapped = $o."$method"(* + 1);
        isa-ok $mapped, H, ".$method answers an object of the class";
        is $mapped<b>, 3, '... with the mapped values';
    }
    is $o<b>, 2, 'the object itself is unchanged';
}

{
    my class Own is Hash { method iterator { (5, 6).iterator } }
    my $o = Own.new((a => 1));
    is $o.head(2).gist, '(5 6)', 'a class with its own iterator is read through it';
    my class OwnList is Hash { method list { (5, 6) } }
    is OwnList.new((a => 1)).reverse.gist, '(6 5)', 'and .reverse through its own list';
    my class Head is Hash { method head { 'mine' } }
    is Head.new((a => 1)).head, 'mine', 'a method of the class wins';
}

{
    my $o = A.new(3, 1, 2);
    is (1 ... $o).gist, '(1 2 3 1 2)', 'an `is Array` object ends a sequence as its list';
    is (1 ...^ $o).gist, '(1 2 1 2)', '... ...^ too';
    is (1, 2 ... $o).gist, '(1 2 3 1 2)', '... after two seeds';
    is (1 ... L.new(3, 1, 2)).gist, '(1 2 3 1 2)', 'an `is List` object too';
    dies-ok { (1 ... A.new).elems }, 'an empty one is refused';
    isa-ok $o.deepmap(* + 1), A, '.deepmap keeps the class';
    is $o.deepmap(* + 1).join(','), '4,2,3', '... with the mapped elements';
    isa-ok $o.duckmap(* + 1), A, '.duckmap too';
    isa-ok L.new(3, 1).deepmap(* + 1), L, '.deepmap of an `is List` object';
    is $o.join(','), '3,1,2', 'the object itself is unchanged';
}

{
    my class I is Int { }
    my $o = I.new(6);
    isa-ok $o.first, I, '.first of an `is Int` object is the object';
    isa-ok $o.min, I, '.min';
    isa-ok $o.max, I, '.max';
    isa-ok $o.sort.head, I, '.sort';
    isa-ok $o.grep(6).head, I, '.grep';
    isa-ok $o.iterator.pull-one, I, '.iterator';
    my class S is Str { }
    isa-ok S.new(value => 'x').first, S, '.first of an `is Str` object';
    is $o.first(* > 7), Nil, '.first without a match';
}
