use Test;

# The core list routines and operators with an object of a List subclass, a
# native array, a list without an end and a Seq that was read before. The
# expected values are rakudo's.

plan 45;

class Triple is List { }
my $object = Triple.new(3, 1, 2);
my \bare = Triple.new(3, 1, 2);

is-deeply ($object X (7, 8)).elems, 2, 'an object in a $ is one operand of X';
is-deeply ($object Z (7, 8)).elems, 1, 'and of Z';
is-deeply (bare X (7, 8)).elems, 6, 'a bare object is its elements in X';
is-deeply $object cmp (3, 1, 2), Same, 'cmp compares the elements';
is-deeply bare cmp (3, 1, 3), Less, 'cmp of a bare object';
ok 3 (elem) $object, '(elem) looks at the elements';
is ($object (|) (7,)).elems, 4, '(|) takes the elements';
is-deeply max($object, 9), 9, 'max orders an object as its list';
is-deeply sort($object, 9).tail, 9, 'and so does sort';
is-deeply minmax($object, 9), 1..9, 'minmax takes the elements';
is ([+] $object), 3, '[+] of one object is its number of elements';
is ([~] $object), '312', '[~] joins the elements';
is list($object).elems, 1, 'list($object) has one element';
is list(bare).elems, 3, 'list(object) has the elements';
is hash($object, 9).keys, '3 1 2', 'hash files an object under its text';

my $range = 1..3;
is ([~] $range), '123', '[~] of a Range in a $';

for $object => [0, 3, 1, 2, 1], $range => [0, 1, 2, 3, 1] -> (:key($list), :value($expected)) {
    my @array = 0, 1;
    @array.splice(1, 0, $list);
    is-deeply @array, $expected, "splice inserts the elements of a lone {$list.^name}";
}
my @several = 0, 1;
@several.splice(1, 0, $range, 5);
is @several.elems, 4, 'one of several stays whole';

my int @native = 3, 1, 2;
is-deeply head(2, @native), (3, 1).Seq, 'head of a native array is a Seq';
is-deeply tail(2, @native), (1, 2).Seq, 'tail';
is-deeply unique(@native), (3, 1, 2).Seq, 'unique';
is-deeply squish(@native), (3, 1, 2).Seq, 'squish';
is-deeply sort(@native), array[int].new(1, 2, 3), 'sort keeps the native type';
is-deeply reverse(@native), array[int].new(2, 1, 3), 'and so does reverse';
is-deeply @native.cache, (3, 1, 2), '.cache is a List';

sub endless { (1..Inf).map({ $_ }) }
is-deeply list(endless)[^2], (1, 2), 'list of an endless list is lazy';
is-deeply produce(&[+], endless)[^3], (1, 3, 6), 'and so is produce';
throws-like { sink reverse(endless) }, X::Cannot::Lazy, 'reverse refuses it';
throws-like { sink sum(endless) }, X::Cannot::Lazy, 'sum refuses it';
is sum(1..Inf), Inf, 'sum of an endless Range';

for &max, &min, &minmax, &sum, &flat -> &routine {
    my $seq = (3, 1, 2).Seq;
    sink routine($seq).raku;
    throws-like { sink routine($seq).raku }, X::Seq::Consumed, "{&routine.name} consumes its Seq";
}

my @a = 1, 2;
my @b = 5, 6;
is-deeply (|@a Z @b), ((1, 2, 5),).Seq, 'a slip gives Z several operands';
is-deeply (|@a X~ @b), ('125', '126').Seq, 'and X with an operator';
is-deeply (Empty X (1, 2)), ((1,), (2,)).Seq, 'an empty slip gives none';
is-deeply (7).produce(&[+]), (7,).Seq, 'produce of one value is a Seq';
is-deeply roundrobin({ a => 1 }.Map, (7, 8))[0], (:a(1), 7), 'roundrobin takes the pairs of a bare Map';

class Summed is Array {
    method total { [+] self }
    method crossed { (self X (1, 2)).elems }
    method listed { list(self).elems }
    method raw(\SELF:) { (SELF X (1, 2)).elems }
}
my $summed = Summed.new(1, 2, 3);
is $summed.total, 6, 'self is the object, not the $ it was called on: [+]';
is $summed.crossed, 6, 'X';
is $summed.listed, 3, 'list';
is $summed.raw, 2, 'a raw invocant is the $';
