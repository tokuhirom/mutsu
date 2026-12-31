# An enum in the body of a loop, an `if` or a `when` shadows an outer key

`my enum G <xx yy>; for ^2 { my enum H (yy => 42); say yy.Int }` died with
"Cannot directly use poisoned alias 'yy'": the body of `for`, `while`, `loop`,
`repeat`, `if` and `when` was taken for the scope around it, so the two keys
looked like two declarations in one scope. Now it prints 42 twice, as in
Rakudo. Two enums of one scope that share a key still poison it (#25742).

The enum of a method now has one type however the method is called, and its keys
are the method's again after the block of an inner enum. A key declared further
on in a block takes the word from the key of an outer enum, but not from a
routine or a type. This also holds in a closure written before the
declaration. The key of a nameless enum in a class body is nearer than that of an
outer enum.
