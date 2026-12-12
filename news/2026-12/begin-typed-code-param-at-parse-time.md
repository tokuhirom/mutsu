# A nested BEGIN sees a typed `&` parameter as its parameterized Callable

A `BEGIN` in a routine that reads a typed code parameter now runs at parse
time and sees `Callable[Int]` for `Int &cb`, as on rakudo. It used to wait in
the prologue, where it saw a plain `Callable` (#20808, ADR-20414):

```raku
sub g(Int &cb) { BEGIN say &cb.raku }   # Callable[Int]
```

The type argument keeps a smiley (`Callable[Str:D]`), as rakudo's does. A
`BEGIN` kept in the prologue still sees an untyped parameter, which is the
remaining part of #20808.
