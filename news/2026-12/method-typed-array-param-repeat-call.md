# A repeated method call binds a typed `@`/`%` parameter

`P.new.take(@noa)` with `method take(A @arg)` worked once and then died with
"Type check failed in binding to parameter '@arg'; expected A but got Array":
the method's fast-dispatch cache took the call after the first, and its binder
checked the whole Array against the element type. A typed aggregate parameter
now keeps the full binder. Getopt::Kinoko's `t/05-another-callback.t` passes.
