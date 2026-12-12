use Test;

# `sum(\SELF)` is `SELF.sum`: a lone instance of a built-in list-like type
# sums the elements it stores, as its `.sum` method does (#21479).

plan 8;

is sum(Buf.new(1, 2, 3)), 6, 'sum of a Buf';
is sum(Blob.new(4, 5)), 9, 'sum of a Blob';
is sum(buf16.new(300, 1)), 301, 'sum of a wider buffer';

class A is Array { }
is sum(A.new(1, 2, 3)), 6, 'sum of an is-Array subclass instance';
is sum(A.new), 0, '... an empty one';
class L is List { }
is sum(L.new(1, 2)), 3, 'sum of an is-List subclass instance';

is sum(A.new(1, 2), 3), 5, 'with several arguments, the instance is one addend (its Numeric)';
is sum(Buf.new(1, 2, 3)), Buf.new(1, 2, 3).sum, 'the routine agrees with the method';
