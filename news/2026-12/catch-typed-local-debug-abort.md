# A debug build no longer aborts on a typed assignment in a `CATCH`

A `CATCH` that handles an exception thrown inside a called routine runs in
that routine's env, before the stack unwinds. An assignment there to the
outer routine's typed variable tripped a debug-build consistency check
added with the baked slot constraints (#14702), and the process aborted
(SIGABRT) while unwinding (#21880). BDD::Behave's hook suites hit it:

```raku
sub g { die "boom" }
sub f { my Int $e; try { g(); CATCH { default { $e = 5 } } }; $e }
say f();   # 5 (a debug build aborted)
```

Release builds were not affected; the type check itself was right.
