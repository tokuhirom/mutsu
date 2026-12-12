# A block that captures a native variable keeps its declared type

A block capturing a `my int $x` compiled its body without the variable's
declared type, so `{ $x + 1 }` did not wrap at the int64 edge and the other
compile-time readers of the declared type treated the captured native as
boxed:

```raku
my int $x = 9223372036854775807;
say { $x + 1 }();   # -9223372036854775808 (was 9223372036854775808)
```

A non-routine block's compiler now inherits the enclosing scope's declared
types, with the block's own parameters removed so they shadow same-named
outer variables (#21343).
