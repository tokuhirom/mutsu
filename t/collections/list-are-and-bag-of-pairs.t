use Test;

# `.are`, the roles in `.^mro(:roles)`, and the weights that Bag and Mix read
# from the pairs of a hash (#25105).

plan 3;

subtest 'are' => {
    plan 14;
    is-deeply ({a => 1}, (1, 2)).are, Iterable, 'a hash and a list';
    is-deeply ({a => 1}, set(1)).are, Associative, 'a hash and a set';
    is-deeply ((1, 2), 1..3).are, Positional, 'a list and a range';
    is-deeply ((1, 2), (1, 2).Seq).are, Iterable, 'a list and a Seq';
    is-deeply ("a", Buf.new(1)).are, Stringy, 'a Str and a Buf';
    is-deeply (set(1), bag(1)).are, QuantHash, 'a Set and a Bag';
    is-deeply (set(1), SetHash.new).are, Setty, 'a Set and a SetHash';
    is-deeply (<1>, <1.5>).are, Allomorph, 'two allomorphs';
    is-deeply (1.5, FatRat.new(1, 2)).are, Rational, 'a Rat and a FatRat';
    is-deeply (Promise.new, Channel.new).are, Awaitable, 'a Promise and a Channel';
    is-deeply (1, Nil).are, Mu, 'Nil is only Mu';
    is-deeply (Nil, 1).are, Mu, '... wherever it stands';
    is-deeply (1, 2).are, Int, 'one type';
    is-deeply (1, "a").are, Cool, 'a class above both';
}

subtest 'the roles of a class in its MRO' => {
    plan 3;
    is Hash.^mro(:roles).map(*.^name), 'Hash Map Associative Iterable Cool Any Mu', 'Hash';
    is Array.^mro(:roles).map(*.^name), 'Array List Positional Iterable Cool Any Mu', 'Array';
    is Slip.^mro(:roles).map(*.^name), 'Slip List Positional Iterable Cool Any Mu', 'Slip';
}

subtest 'the elements of a Bag' => {
    plan 6;
    is-deeply %(a => 1..3).Bag, bag(<a a a>), 'a range as a weight is its count';
    is-deeply (a => 1..3).Mix, mix(<a a a>), '... for a Mix';
    is (mix("m" => 1.5),).Bag.keys.head.^name, 'Mix', 'a Mix in a list is one element';
    is (bag("m"),).Bag.keys.head.^name, 'Bag', 'a Bag too';
    is (set("m"), set("n")).Bag.elems, 2, 'and Sets';
    is bag(<1 b>).join("|").chars, 7, 'join reads the key of a pair and its count';
}
