# A sub can write through a variable bound to a missing element

- `my %h; my $x := %h<k>; sub s { $x<a> = 5 }; s()` never ended, and `$x++`, `$x += 1` or `$x //= 5` in a sub ran out of stack: the container of the new element came to hold itself. The variable's own container becomes the element's now.
- `$x = {a => 1}; $x<b> = 2` in a sub or closure kept only `b`.
- Of two closures that write elements of `$x` in turn, the second one lost its writes.
- `inc $x{$k}` with an `is rw` parameter works a second time in a closure.
- `sub s($v) { $x = $v }` stored nothing in the hash when `$x` is bound to a missing element and the assignment ends the sub; a copy `my $old = $x` taken in such a sub changed with the element.
- `Nil` given to such a sub resets `$x` to its type or its `is default` value. It stored `Any`, or died for a typed variable.
