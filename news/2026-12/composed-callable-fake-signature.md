# Composed callables expose their Block and FakeSignature identity

The `o` composition operator now returns a `Block` mixed with Rakudo's
`FakeSignature[Int,Int,ReturnType]` role for ordinary callables as well as
`WhateverCode` operands (#9940). Its `.signature` reports the capture
`(|args)`, while `.arity` and `.count` continue to reflect the right-hand
callable's call parameters. The composed callable still invokes the right
operand and passes its result to the left operand.
