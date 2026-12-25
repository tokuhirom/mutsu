# A wrapped core routine runs its wrappers through its code object

After `&uc.wrap(...)` only a call by name ran the wrapper. `(&uc)("a")`,
`my &k = &uc; k("a")` and a routine that gets `&uc` as an argument now run it
too, and so do operators (`(&infix:<+>)(1, 2)`).

A `my sub uc` that hides a wrapped core `uc` no longer runs the wrapper of the
core one.
