# Every block that reads `@_` declares it as its own slurpy

`sub f { for 1, 2 { say @_ } }` printed the arguments of `f` for each element.
`@_` belongs to the innermost block that can take a signature, as in Rakudo:
the block of `for` gets the element, `given` and `with` the topic, `while`,
`if`, `elsif`, `unless` and `else` the value of the condition. The routine takes
no argument then. A block still reads the `@_` around it once the code before it
has read it.

`given 5 -> *@_ { }`, `while f() -> *@_ { }` and the values of
`(while f() -> $x { ... })` work now, too.
- A `start` without a block reads the placeholders of the block around it
  (`{ await start $^a + $^b }`).
