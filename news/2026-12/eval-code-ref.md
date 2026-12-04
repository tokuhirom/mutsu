# `&EVAL` is a code object that evaluates in its caller's scope

`&EVAL("1 + 2")` already worked as a call, but `&EVAL` as a value was `Nil`: it
could not be stored, passed to `map`, or introspected. It is now a setting routine
(ADR-20164) with rakudo's signature:

```
($code is copy where { ... }, Str(Any) :$lang is copy = "Raku",
 PseudoStash :context($ctx), Str(Any) :$filename = Str, Bool(Any) :$check, *%_)
```

As in rakudo, a call through the code object evaluates in the lexical scope of the
frame that calls it. For example, `my &e = &EVAL; e('$x')` sees the caller's `$x`.
An explicit `:context` overrides the caller's scope.

`&EVALFILE` waits for #20221. Rakudo declares it as a proto, `($, *%)`, and a
setting row cannot declare that shape yet.
