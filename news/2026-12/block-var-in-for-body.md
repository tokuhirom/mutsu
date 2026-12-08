# `&?BLOCK` in a `for` body names the body inside closures and next to `CATCH`

A `for` body runs inline, and `&?BLOCK` in it was resolved at run time: inside
an enclosing block or `start { }` that found the enclosing block's own
`&?BLOCK` (a recursive walk then recursed into the outer block until the
stack ran out), and in a body with a `CATCH` phaser a call `&?BLOCK(...)`
found nothing ("Unknown function: ?BLOCK"). The compiler now reads `&?BLOCK`
in the inline body from the slot that holds the loop's materialized block
(#20449). Concurrent::File::Find walks directories this way, inside `start`
and next to a `CATCH`.
