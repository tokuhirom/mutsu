# Long decimals next to Nums no longer stop a compiled body

A decimal of more digits than 64-bit parts hold (`0.4472135954999579392818…`)
is a big `Rat`. A compiled method or block that multiplied, added or compared
one with a `Num` handed the statement back to the interpreter, and after eight
such calls was not used again, even for plain `Num`s. Such operands are now
computed in the compiled body.
