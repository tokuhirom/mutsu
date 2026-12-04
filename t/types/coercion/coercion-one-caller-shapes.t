use Test;

# The QuantHash, `Map`/`Hash` and `IO` coercions are answered by their
# method-table rows alone (ADR-11276 §9.207), over the shapes the VM's former
# name-matching interceptors took.

plan 19;

my @a = <a b b c c c>;
is-deeply @a.Set, set(<a b c>), '.Set of an Array';
is-deeply @a.Bag, bag(<a b b c c c>), '.Bag of an Array';
is @a.Mix.total, 6, '.Mix of an Array';
isa-ok @a.SetHash, SetHash, '.SetHash';
isa-ok @a.BagHash, BagHash, '.BagHash';
isa-ok @a.MixHash, MixHash, '.MixHash';
is-deeply 42.Set, set(42), 'a scalar becomes one element';
is-deeply (a => 3).Bag, (a => 3).Bag, 'a Pair keeps its weight';
is (1..3).Bag.total, 3, 'a Range';

class W { method WHICH { ValueObjAt.new("W|1") } }
is (W.new, W.new).Set.elems, 1, 'a user WHICH keys the elements';

is-deeply (a => 1, b => 2).Map, Map.new((a => 1, b => 2)), '.Map of a List of Pairs';
is-deeply (1, 2, 3, 4).Hash, {1 => 2, 3 => 4}, '.Hash pairs up a List';
throws-like { 42.Hash }, Exception, '.Hash of an odd scalar dies';

is "foo/bar".IO.basename, 'bar', '.IO of a Str';
isa-ok 42.IO, IO::Path, '.IO of an Int';
ok IO::Path::Unix.IO =:= IO::Path::Unix, 'an IO::Path subclass type object is its own .IO';
throws-like { "a\0b".IO }, X::IO::Null, 'a null byte in the path';
throws-like { Date.IO }, X::Parameter::InvalidConcreteness, 'Date.IO on the type object';
throws-like { DateTime.IO }, X::Parameter::InvalidConcreteness, 'DateTime.IO on the type object';
