# A lazy gather resumes inside given/when/default clauses

A lazy pull of a `gather` suspends the body at a `take` and later resumes it
from the saved position. The pull driver can only re-enter a top-level op, and
`when`/`default` clauses run as nested ranges. So a `take` inside one resumed at
the wrong place: `(gather { given "x" { default { take 2 } } }).map({ $_ })`
produced `(2 2 2)`, and a second `take` in a `when` body was lost.

`given`, `when` and `default` are now resumable regions, as `try` and `do`
blocks already were. Each parks a continuation that records where its body goes
on, chaining the state of any clause or loop nested inside it. The `given`
keeps the topic its body was using across the suspension. Net::OSC's
`t/OSC/Message.t`, whose message parser takes inside `given`/`when`, now passes
25/25, the same as on rakudo (#20566).
