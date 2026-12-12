# `IterationBuffer.append`/`.prepend` type-check their argument

`IterationBuffer.append` and `.prepend` accepted any list and spliced its
elements in. Rakudo declares both as taking an `IterationBuffer:D $buffer`, so
`$b.append([3, 4])` fails with `X::TypeCheck::Binding::Parameter` ("Type check
failed in binding to parameter '$buffer'; expected IterationBuffer but got
Array ([3, 4])"). The two rows now raise the same error for any argument that
is not an `IterationBuffer` (#20711).
