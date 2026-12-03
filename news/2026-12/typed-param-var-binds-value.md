# A typed parameter that cannot flatten holds its value, not a Scalar

Rakudo gives a plain `$` parameter a read-only Scalar only when its nominal
type relates to `Iterable`: `Mu`, `Any`, `Cool`, `Iterable`, or a type that
composes it, such as `List`, `Hash` or `Range`. Any other parameter binds the
value itself. Its `.VAR` is that value, and an assignment to it is "Cannot
assign to an immutable value", the same as for `my $b := 1`. mutsu wrapped
every such parameter in a Scalar (#20128).

```raku
sub mm(Int $a) { $a.VAR.^name }; say mm(4);         # Int (before: Scalar)
sub b(Positional $x) { $x.VAR.^name }; say b([1]);  # Array (before: Scalar)
sub u($a) { $a.VAR.^name }; say u(4);               # Scalar, as before
```

A parameter's bind mode now follows rakudo's rule for every builtin type and
role, using the raku-checked type catalog. Each binder marks such a parameter
`Immutable` rather than as a read-only alias. A parameter typed with a user
class, a user role or a subset still gets its Scalar for now (#20151): telling
whether such a type composes `Iterable` needs the type registry.
