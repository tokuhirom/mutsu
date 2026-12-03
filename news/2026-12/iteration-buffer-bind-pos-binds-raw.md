# `IterationBuffer.BIND-POS` binds a variable's container

Rakudo declares `IterationBuffer.BIND-POS(int $pos, Mu \value)`, so after `$b.BIND-POS(0, $s); $s = 5`, the buffer's element is `5`. mutsu stored the value `$s` had at the call, since its method row receives values only.

The call site that already hands `push`/`unshift` the variable's shared cell (#17658) now does the same for `BIND-POS`'s value argument, though not its position (#20018).
