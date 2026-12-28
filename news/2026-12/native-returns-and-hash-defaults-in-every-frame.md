# Native return types and hash defaults agree in every call frame

A nightly run calls every routine of `t/` on the general call frame and compares
it with the short ones. It found two differences, and both were bugs a program
could meet:

```raku
my &g = sub ($p --> int) { $p };
say g(True).raku;                  # 1, was Bool::True

my &b = -> %h = ${a => 1} { %h.raku };
say b();                           # {:a(1)}, was ${:a(1)}
```

A routine whose return type is a native type now unboxes the value of a variable
its body ends in or returns, whichever way it is called; an `is rw` routine
still hands back the variable. The default of an `@` or `%` parameter is bound
without the item that holds it.

A long-running `mutsu` moves its code to huge pages from a helper thread. Under
a limit on address space (`ulimit -v`) that thread could run out of memory and
end the program. It now leaves such a process alone.

Tests: `t/routines/sub-call-with-callframe-in-body.t`.
