# Assigning to an `@` name bound to a List stores into the List

`my @q := (1, 2); @q = 4` replaced the bound List with a new Array. The name is
bound to the List itself, so the assignment is `List.STORE`, as in rakudo: it
assigns into each element, and dies with `X::Assignment::RO` at the first one
that is no container (`Cannot modify an immutable Int (1)`). A Range and a Blob
are refused whole.

The rule holds wherever the name is assigned: a routine's `@p` parameter that
was given a List, a closure, an attribute (`@!a := (1, 2)`, also through its
accessor), `our`, `constant @c = 1, 2` and `my @l is List`. When the elements are
containers, they are type-checked, reset to their own default when the values run
out, and all values are read before the first store (`@q := ($a, $b); @q = $b, $a`
swaps). `constant @c = [1, 2]` and `constant %h = {...}` hold a real Array and
Hash, and assigning to them now works (#23448).
