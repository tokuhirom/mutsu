# A promise's dynamic context reaches the code it runs

Binding `nqp::ctx` to a promise's `$!dynamic_context` and running code with that promise as
`$*PROMISE` now lets the code read the dynamic variables of that context, as in Rakudo.
ParaSeq hands its caller's dynamic variables to its worker threads this way (#24424).
