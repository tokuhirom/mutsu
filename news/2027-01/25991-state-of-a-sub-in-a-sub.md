# A `my sub` keeps a `state` of its own for each call of the routine around it

A sub declared in a routine is a new clone for every call, so its `state`
variables and its `once` start afresh. Closures that called such a sub shared
one `state` between the calls, and the sub's own call and its code object
counted apart:

```raku
sub mk { my sub h { state $n = 0; ++$n }; sub { h() } }
my &f = mk(); say f(), f();   # 12
my &g = mk(); say g(), f();   # 13, was 34
```
