use Test;
use NativeCall;

# A `CArray[T]` instance iterates through its `list` (`Any.iterator` is
# `self.list.iterator`), so a CStruct element arrives as the struct object,
# not as its raw pointer (#21447, CSS::Properties).

plan 8;

class P is repr("CStruct") { has uint16 $.n; }
my $c = CArray[P].new: |(P.new(n => 1), P.new(n => 2));

is $c.iterator.pull-one.^name, 'P', '.iterator yields the struct object';
is-deeply $c».n, (1, 2), 'hyper method call reaches each struct';
is-deeply $c.list».n, (1, 2), '.list then hyper';
is-deeply $c.map(*.n).List, (1, 2), '.map reads the structs';

my $i = CArray[int32].new(3, 4);
is $i.iterator.pull-one, 3, 'int CArray .iterator';
is-deeply $i».succ, (4, 5), 'int CArray hyper';

# A plain class declaring only `list` iterates through it too.
class L { method list { (1, 2, 3) } }
is L.new.iterator.pull-one, 1, 'own list answers .iterator';
class B { method list { (5, 6) }; method iterator { (7, 8).iterator } }
is B.new.iterator.pull-one, 7, 'own iterator wins over own list';
