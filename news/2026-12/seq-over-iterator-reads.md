# A `Seq` over an iterator is read only as far as asked

`Seq.new((1..*).iterator)[2]` never returned: a subscript read the iterator to
its end. It now pulls up to the index and goes on from there at the next read.

`$seq[1]:exists` is True for an element that was not read yet, `for $seq { print
$_ }` prints the elements instead of nothing, and `Seq.new($iterator) ~~ (1, 2,
3)` compares them.
