# Typed containers convert and check every element

A container whose element type is a coercion type (`my Int() @a`,
`Array[Int()]`, `has Int() %.h`) converts each element however it is stored:
element, slice and list assignment, `push`, constructor arguments and
attribute defaults. The type now prints as Rakudo's does, `Array[Int(Any)]`.

A typed array or hash held in an untyped `$` variable or a `%` attribute
assigned through its accessor silently took elements of the wrong type; it now
refuses them. The error names the variable that declared the container, and a
refused `:=` reports the `BIND-POS` that has no candidate (#23307).
