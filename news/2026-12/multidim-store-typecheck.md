# A multi-dimensional store type-checks a typed array

`@a[i;j] = v` into a typed container now runs the element type checks rakudo
runs, before anything is written. The level it autovivifies is checked
against the enclosing container's element type: `my Int @a; @a[1;0] = 1` dies
with "Type check failed for an element of @a[1]; expected Int but got Array
([])" and leaves `@a` empty. The leaf value is checked against an existing
typed inner array. An exception from a subset's `where` propagates. The same
applies to `%h{a;b}` and to slice stores. A gap the store grows now reads as
the element type object, and an autovivified positional level is itemized as
in the chained `@a[1][0]` form. So `my Array @a; @a[1;0] = 1` gives
`Array[Array].new(Array, $[1])`, as in raku (#21033).
