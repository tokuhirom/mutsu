# An enum in the body of a loop, an `if` or a `when` shadows an outer key

`my enum G <xx yy>; for ^2 { my enum H (yy => 42); say yy.Int }` died with
"Cannot directly use poisoned alias 'yy'": the body of `for`, `while`, `loop`,
`repeat`, `if` and `when` was taken for the scope around it, so the two keys
looked like two declarations in one scope. Now it prints 42 twice, as in
Rakudo. Two enums of one scope that share a key still poison it (#25742).
