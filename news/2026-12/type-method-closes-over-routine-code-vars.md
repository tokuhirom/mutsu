# A method of a type declared in a routine calls the routine's `&` parameters

A method of a class (or grammar) declared inside a routine died with
`Unknown function` when it called one of the routine's `&`-sigiled parameters
or `my &` variables:

```raku
sub mk(&foo) { class C { method m($x) { &foo($x) } }; C.m(1) }
say mk(-> $r { "V:$r" });   # rakudo and now mutsu: V:1
```

A method closes over its declaring frame's variables only for the names its
compiled body reads, and a call `foo(...)` or `&foo` counts as a read of the
variable `&foo` only when the compiler knows an enclosing scope declares it.
Two compilers did not: the one that composes a package-scoped type at parse
time (ADR-20414), which now gets the `&` names of the parser's open scopes, and
the declaration-chunk compiler of a type nested in a type body (an action class
inside a grammar), which now inherits them from the enclosing compiler.

Stache's `t/basic.t`, whose renderer declares a grammar with a nested `Actions`
class calling the `:&text` and `:&interp` callbacks, now matches rakudo (#20804).
