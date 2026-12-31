# `state` in a sub declared in a method starts anew

A sub with parameters declared in a method kept the values of its `state`
variables from one call of the method to the next, while Rakudo starts them
anew:

```raku
class K { method m { sub f($x) { state $n = 0; ++$n }; f(1); f(1) } }
say K.m, K.m;    # 22, was 24
```

The declaration recorded the identity of the new sub under the package that was
running, and a call asked for it under the class. The same applied to `once` in
such a sub, and to calling the sub through a variable holding it.
