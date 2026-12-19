# `[*] |@l` no longer calls `slip()` per reduction

The parser turned the `|` of a reduction operand (`[*] |@l`, `[+] |%h.values, 2`)
into a call of the `slip` routine, which went through the general function
dispatch on every evaluation (~15k instructions). It is now the prefix `|`,
compiled as one `MakeSlip`, as `|EXPR` is everywhere else. `[*] |@l` went
from about 26.7k to 11.1k instructions per evaluation; the short-circuiting
reductions (`[&&]`, `[||]`, `[//]`) recognise the prefix form as a slip
operand, as they recognised the call.
