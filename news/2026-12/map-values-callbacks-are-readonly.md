# `.map`, `.grep` and `.first` over a Map's values cannot assign to the topic

The `.values` of a `Map`, or of a hash that stores bare values (a slurpy
`*%_`), are the values themselves. #19816 made a `for` over them refuse
`$_ = ...`. The same assignment from a `.map`, `.grep` or `.first` callback
was still accepted: it did not change the Map, but rakudo dies with "Cannot
assign to an immutable value" (#19839).

Such a `.values` Seq now records that it holds values, not containers. The
record survives the consuming method's rebuild of the Seq. `.map`, `.grep`
and `.first` over it decide the callback's topic element by element, as they
already did for an immutable `List`: a bare value is read-only, and a
container held as a Map value is still mutable. A `.values` receiver is no
longer treated as "decided at the call site" by the compiler, because only the
run time knows whether it belongs to a Hash, whose values are containers, or
to a Map, whose values are not. An ordinary Hash's or Array's `.values` still
hand the callback the element's own container.
