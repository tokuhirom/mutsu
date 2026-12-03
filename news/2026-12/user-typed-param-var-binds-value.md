# A parameter typed with a user class holds its value, as a builtin-typed one does

#20128 made a `$` parameter whose builtin type cannot flatten (`Int $a`,
`Pair $p`) bind the value itself rather than a read-only Scalar, as rakudo
does. A parameter typed with a user class, a user role or a subset still got
its Scalar, because the bind mode was decided from the declaration alone,
before the type was known (#20151).

```raku
class C {}
sub k(C $a) { $a.VAR.^name }; say k(C.new);   # C (before: Scalar)
subset S of Int;
sub s(S $a) { $a.VAR.^name }; say s(3);       # Int (before: Scalar)
class D does Iterable { method iterator { (1,).iterator } }
sub d(D $a) { $a.VAR.^name }; say d(D.new);   # Scalar, as before
```

A user nominal type now has its own bind mode, `Nominal`. The binder resolves
it against the type registry when it binds. The value is bound bare unless
the type composes `Iterable`; a subset answers for its refinee, and a type
that is not registered yet keeps the Scalar. The answer is memoized per
type for the registry's current generation, so a call pays one hash lookup
per such parameter. A
qualified name (`Outer::Inner $x`) is now read whole, where the base-name
split used to cut it at the first `:`.
