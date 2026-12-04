# The atomics, `cas` and `&EVALFILE` are rakudo's protos with their candidates

`&atomic-fetch`, `&atomic-assign`, the `&atomic-*-inc` / `-dec` / `-add` / `-sub`
routines, `&cas` and `&full-barrier` were single subs whose body called the builtin of
the same name. Their `.signature` and `.candidates` differed from rakudo's, which
rakudo-divergences entry C19 recorded. `&EVALFILE` had no code object at all.

Each is now a setting row in rakudo's own shape (`core.c/atomicops.rakumod`): a
lexical `proto` with its `multi` candidates, whose bodies are the `nqp::` atomic ops
mutsu already implements. All thirteen signatures and candidate lists match rakudo
2026.11, and C19 is gone. `&EVALFILE` evaluates the file in its caller's scope.

Three dispatch fixes made this possible, and they apply to any multi dispatcher taken
as a value and called after its declaring scope has exited:

- **Its signature.** The dispatcher keeps its `{*}`-only proto, so it answers the
  proto's signature. Before, it answered the generated `(;; Mu |)`.
- **A family with one candidate.** The call is still a dispatch, so a check only
  dispatch makes still applies. For example, an `atomicint $t is rw` candidate
  refuses a plain `Int` variable, and a mismatch raises `X::Multi::NoMatch`.
- **A call the proto's arity refuses.** It dies with the proto's binding error, as
  rakudo's does: `&cas($x)` reports
  `Too few positionals passed; expected 2 or 3 arguments but got 1`.

A row may name its own routine (`&cas`) inside its source without compiling itself
again.
