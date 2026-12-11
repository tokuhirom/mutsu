# An inner sub no longer outlives its routine because the call made a closure

A routine that declares a `sub` of its own registers it while the body runs
and restores the routine registry on return, so the inner sub is lexical to
the call. The restore was skipped whenever the call made any closure, in case
the closure called the inner sub by name after the call. So a `.wrap` wrapper
or a `.map` block, which names nothing of the sort, left the inner sub
registered, and `::("&wp")` from outside found it (rakudo: `X::NoSuchSymbol`).

The compiler now records, per routine body, whether a closure in the body or
in one of its own routines names one of the body's routines, or runs `EVAL`
(`CompiledCode::closures_name_inner_routines`). Only then does a closure made
during the call keep them registered; a closure handed to `.tap` that calls
the inner sub still finds it.

Closes #20997.
