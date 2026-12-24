use Test;

# .fmt, smartmatch and the set operators on quant hashes of any kind.
# #23503

plan 36;

# One directive takes the keys, two take the keys and the weights.
is set("a").fmt, "a\tTrue", '.fmt of a Set has the keys and what they weigh';
is <a a>.Bag.fmt, "a\t2", '.fmt of a Bag has the counts';
is <a a>.Bag.fmt("%s"), 'a', 'one directive is for the key';
is <a a>.Bag.fmt("%s-%s"), 'a-2', 'two are for the key and the count';
is <a b>.Set.fmt("%s", ",").comb.sort.join, ',ab', 'the second argument joins them';
is set().fmt("%s", ",").raku, '""', 'an empty one gives an empty text';

# A match with a Set looks at the keys only.
ok (1, 1).Mix ~~ (1, 1).Set, 'a Mix with those keys matches a Set';
ok (1, 1).Bag ~~ (1,).Set, 'so does a Bag, whatever its counts';
nok (1, 1).Bag ~~ (1,).Bag, 'a Bag with other counts does not match a Bag';
ok (1, 1).BagHash ~~ (1, 1).Mix, 'one with the same weights matches a Mix';
nok (1, 2).Set ~~ (1,).Set, 'another set of keys matches nothing';

# An operand is read as a quant hash of its own kind.
is infix:<(+)>(set("a")).raku, '("a"=>1).Bag', 'one operand of (+) is a Bag';
is infix:<(|)>("a").raku, 'Set.new("a")', 'one operand of (|) is a Set';
is ({a => 1} (+) {a => 2, b => 1}).raku.comb.sort.join,
    '("a"=>3,"b"=>1).Bag'.comb.sort.join, 'the values of a hash are counts';
is (set() (+) set()).raku, 'bag()', 'two empty Sets add up to an empty Bag';
is (mix("a") (&) set("a")).raku, '("a"=>1).Mix', 'with a Mix the result is a Mix';
is (bag("a") (+) set("a")).raku, '("a"=>2).Bag', 'with a Bag it is a Bag';
is ([(+)] set(1), set(1), set(1)).raku, '(1=>3).Bag', 'three Sets count up';
is ([(-)] bag(1, 1, 1), set(1)).raku, '(1=>2).Bag', 'and are taken away once';
is (set(1, 2) Z(&) set(2)).elems, 1, 'Z with a set operator takes each set as one operand';

# An element is there if it has a weight.
nok {b => 0} (cont) "b", 'a key of a hash with a weight of zero is not';

# A range has the values it steps through.
ok 41.5 (elem) (41.5..50), 'the first value';
nok 50 (elem) (41.5..50), 'an end that no step meets is no element';
ok 50 (elem) (1..50), 'one that is met is';
nok 3 (elem) (1..^3), 'an excluded end is not';
nok 2.5 (elem) (1..5), 'nor a value between two steps';
ok 2.5 (elem) (1.5..5), 'the steps start from the first value';
ok 43.5 (elem) (41.5..45), 'whatever it is';
ok "b" (elem) ("a".."c"), 'a range of texts too';
ok (1..3).Set eqv set(1, 2, 3), 'and a Set of a range has just those';

# A Failure as an operand is thrown.
for &infix:<(|)>, &infix:<(elem)>, &infix:<(+)> -> &op {
    throws-like { op("x", Failure.new("boom")) }, Exception, message => /boom/,
        "&op.name() throws a Failure on its right";
}

# A pair for each element with its weight.
is <a a>.Bag.iterator.pull-one.raku, ':a(2)', 'the iterator of a Bag gives pairs';
is <a>.Set.iterator.pull-one.raku, ':a', 'that of a Set as well';
is (:a(1.1), :b(2.2)).MixHash.pairs.sort(*.key).map(*.value).List.raku, '(1.1, 2.2)',
    'the weights of a MixHash are what was given';
