# `&f` of a module's routine runs the same code as `f()`

A module's routines are registered before its body runs, compiled apart from the
scopes around them. A plain call used the code compiled in place later, but a
call through the code object kept the early one:

```raku
module MM {
    class K { method o { 'outer' } }
    sub f { K.o }
    sub count { state $c = 0; ++$c }
    {
        my class K { method o { 'inner' } }
        say (&f)();             # outer; it was inner
        say (&count)(), count;  # 12; it was 11
    }
}
```

So was a routine of a module in an `EVAL` once `Test` was loaded. Every way to
call the routine now runs the code compiled in place.
