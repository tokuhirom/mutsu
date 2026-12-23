# `for @a[0] { }` binds the element itself

A loop over one element (`for @a[$i] { }`, `for %h<k> { }`) ran over a hidden
copy and stored it back afterwards. So the loop created a missing element even
with an empty body, a store to the element inside the body was lost, a closure
or a binding kept the copy, and a write before an exception disappeared. The
topic is now the element's container, as in Rakudo:

    my @a = 1, 2;
    for @a[5] { }               # @a is still [1, 2]
    for @a[@i] { $_++ }         # writes each selected element
    for $o.list[0] { $_ = 9 }   # writes through an accessor

An element of an immutable List or Map refuses the write, and `.VAR.name`
in the body names the array or the variable the topic came from (#23183).

A list held in a scalar is one position, its element count, wherever `@a[$i]`
names a container: a bind, an `is rw` argument, `++`, `given` and `with` took
it for a slice, or did nothing.
