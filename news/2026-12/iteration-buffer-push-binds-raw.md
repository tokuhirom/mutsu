# `IterationBuffer.push` and `.unshift` bind a variable's container

Rakudo declares `IterationBuffer.push(Mu \value)` and `.unshift(Mu \value)`, so the buffer stores the argument itself. After `$b.push($x); $x = 6`, the buffer holds `6`. mutsu's method rows received only values, so the buffer kept the value `$x` had when it was pushed. `nqp::push` already bound its operand's container since #17957.

A `push`/`unshift` call site now hands a buffer each `$`-scalar argument as its variable's shared cell, the same cell an `is rw` parameter binds, before any dispatch lane reads it (#17658). Array arguments, literals and readonly terms are passed through unchanged. `Array.push` is untouched: it still copies into a fresh container.
