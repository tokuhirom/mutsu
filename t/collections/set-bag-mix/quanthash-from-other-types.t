use Test;

# What one of the six quant hashes, or a list of pairs, becomes as another one.
# #23503

plan 65;

# An empty one is of the type it was made from.
is-deeply ().Mix.Bag, bag(), 'an empty Mix as a Bag';
is-deeply ().Set.Mix, mix(), 'an empty Set as a Mix';
is ().BagHash.Set.raku, 'set()', 'an empty BagHash as a Set';
is ().Mix.SetHash.raku, 'SetHash.new()', 'an empty Mix as a SetHash';
is Mix(bag()).raku, 'mix()', 'Mix() of an empty Bag';
is Set(set("a")).raku, 'Set.new("a")', 'Set() of a Set is its elements';
is Bag(set("a")).raku, '("a"=>1).Bag', 'Bag() of a Set counts its elements';
is Mix(bag("a", "a")).raku, '("a"=>2).Mix', 'Mix() of a Bag keeps the counts';

# The value of a pair is a weight: a Bool for a Set, a number for the others.
is (e => "meow").Set.raku, 'Set.new("e")', 'text is true';
is (e => "").Set.raku, 'set()', 'empty text is false';
is (e => ()).Set.raku, 'set()', 'an empty list is false';
is (e => (1,)).Set.raku, 'Set.new("e")', 'a list with an element is true';
is Set.new-from-pairs(e => "meow").raku, 'set()',
    'a named argument is no pair for new-from-pairs';
is Set.new-from-pairs((e => "meow")).raku, 'Set.new("e")', 'a pair in parentheses is';
is (e => "3").Bag.raku, '("e"=>3).Bag', 'text with a number is that count';
throws-like { (e => "meow").Bag }, X::Str::Numeric, 'other text is refused as a count';
is (a => 2, b => 0).Bag.raku, '("a"=>2).Bag', 'a weight of zero is no element';
is (e => 1, e => 0).Set.raku, 'Set.new("e")', 'one true weight is enough for a Set';

# An itemized pair is a pair with its weight.
is ((a => 3).item, "g").Mix<a>, 3, 'an itemized pair in a list';
is ((a => 0).item, "g").Set.raku, 'Set.new("g")', 'and its zero weight counts';
is Bag.new-from-pairs(((a => 2).item,)).raku, '("a"=>2).Bag', 'and for new-from-pairs';

# The lower-case ones take elements, whatever they are.
is set((a => 2)).elems, 1, 'a pair is one element of a set';
is bag((a => 2)).raku, '(:a(2)=>1).Bag', 'or of a bag, with a count of one';
my @pairs = a => 1, b => 2;
is bag(|@pairs).elems, 2, 'pairs of a slip are elements';
is set(%(a => 1)).elems, 1, 'the pairs of a hash too';
for &set, &bag, &mix -> &made {
    throws-like { made(a => 2) }, X::Multi::NoMatch, "&made.name() has no named argument";
}

# A parameterized one names its type, and an operation on it does not.
is Set[Str].new("a").raku, 'Set[Str].new("a")', '.raku names the element type';
is Set[Str].new("a").^name, 'Set[Str]', '.^name too';
is Set[Str].new("a").gist, 'Set[Str](a)', '.gist too';
is Set[Str].new("a").SetHash.^name, 'SetHash', 'another type is a plain one';
is Set[Str].new("a").Bag.^name, 'Bag', 'so is a Bag of it';
ok Set[Str].new("a").isa(Set[Str]), 'it is one of its type';
ok Set[Str].new("a").isa(Set), 'and of the plain one';
nok Set[Str].new("a").isa(Set[Int]), 'but not of another';
nok Set[Int].new(1) eqv set(1), 'it is not equivalent to a plain one';
ok Set[Int].new(1) eqv Set[Int].new(1), 'only to one of its type';
throws-like { Set[Int].new("a") }, X::TypeCheck::Binding, 'an element of another type is refused';

# .hash keeps each key as it is and constrains the weights; .Hash does not.
is bag(1, "1").hash.elems, 2, '.hash has a key for each element';
is bag(1).hash.keys.head.WHAT, Int, 'and the key is the element';
is bag("a").hash.of, UInt, 'the values of a Bag.hash are counts';
is bag("a").Hash.of, Any, 'those of a Bag.Hash are anything';
is set("a").Hash<a>, True, 'the weight in a Set is True';
my %typed := bag("a").hash;
dies-ok { %typed<c> = "x" }, 'text is no count for a Bag.hash';
my %free := bag("a").Hash;
lives-ok { %free<c> = "x" }, 'but fine for a Bag.Hash';

# A variable declared with one.
my SetHash %of-sets;
is %of-sets.^name, 'Hash[SetHash]', 'my SetHash % is a Hash of SetHashes';
%of-sets<a><x> = True;
is %of-sets<a>.raku, 'SetHash.new("x")', 'its elements come to be SetHashes';
my BagHash %of-bags;
%of-bags<a><x>++;
%of-bags<a><x>++;
is %of-bags<a>.raku, '("x"=>2).BagHash', 'those of a my BagHash % BagHashes';
my MixHash %of-mixes;
%of-mixes<a><x> = 2.5;
is %of-mixes<a><x>, 2.5, 'those of a my MixHash % MixHashes';
is %of-mixes<a>.^name, 'MixHash', 'by type too';
my %ints is SetHash[Int];
%ints{1} = True;
%ints{2}++;
is %ints.elems, 2, 'an is SetHash[Int] takes Int elements';
dies-ok { %ints<a> = True }, 'and no others';
my %counts is BagHash[Int] = 1, 2, 2;
is %counts{2}, 2, 'an is BagHash[Int] is initialized with its elements';
is %counts.^name, 'BagHash[Int]', 'and stays one';

# The key of a pair repeated by its value.
is-deeply (5 => 2,).map({ .key xx .value }).flat.List, (5, 5), '.key xx .value repeats the key';
is-deeply bag(-5).pairs.map({ .key xx .value }).flat.List, (-5,), 'and an element of a Bag';

# A pair keeps its key where it is slipped into a list, and elements that a
# binding gave a container count as what they hold.
is-deeply (|(42 => 1), 5).head.key, 42, 'a slipped pair keeps an Int key';
is-deeply (|(42 => 1), "g").Set.keys.grep(Int).head, 42, 'and so does a Set of it';
my @held = a => 2;
my $element := @held[0];
is @held.Bag.raku, '("a"=>2).Bag', 'a pair in a bound element has its weight in a Bag';
is @held.Mix.raku, '("a"=>2).Mix', 'and in a Mix';
is Bag.new-from-pairs(@held).raku, '("a"=>2).Bag', 'and for new-from-pairs';

# A class that does Baggy holds its elements in a Bag, also when it has none.
class Counted does Baggy { }
is Counted.new.elems, 0, 'a class that does Baggy can be empty';
is-deeply Counted.new.invert.List, (), 'and has no pairs to invert then';
is Counted.new("a", "a").Bag.raku, '("a"=>2).Bag', 'with elements it counts them';
