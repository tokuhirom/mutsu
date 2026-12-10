# A named sub's write to a free variable no longer needs a by-name replay

When a named sub wrote one of its free variables (`sub bump { $acc += 5 }`),
the call paths (fast, light, light-typed and the general named entry)
recorded the variable's *name* at exit. The call site then copied the env
value of that name into the caller's local slot. ADR-19693 retires such
by-name writebacks: a write reaches the variable's container, which the caller
reads directly.

Running the whole `t/` and roast suites with the replay disabled showed exactly
one shape that still depended on it: a sub nested in a routine, writing a
*typed* variable of that routine, such as an untyped or `Cool`-typed
`is copy` parameter (an untyped parameter is recorded as `Any`). The
nested-sub capture skipped boxing a typed variable, because a cell write used
to bypass the by-name type check. The capture now boxes it and registers the
variable's type constraint on the cell, so the write reaches the routine and
a violating write still dies. This also fixes a wrong answer:

```raku
sub f(Int $x is copy) { sub g { $x = "a" }; g(); $x }
say f(1);   # was "a"; now dies with X::TypeCheck::Assignment, as on rakudo
```

The four replay loops are gone, along with the three helpers that existed
only to keep a replay from clobbering an unrelated same-named variable
(`is_unit_lexical_of`, `is_mainline_lexical_write`, `is_lexsub_alias_write`).
