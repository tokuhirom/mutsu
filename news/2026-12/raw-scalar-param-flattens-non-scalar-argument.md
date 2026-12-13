# An `is raw` scalar parameter flattens a non-Scalar argument

An `is raw` `$` parameter binds the argument itself. When the argument is a
Range, List, Seq, Hash or Set there is no Scalar around it, so
`my @a = $x` and `for $x` see the elements, as in rakudo. mutsu wrapped the
parameter in an item anyway and answered one element (#21427):

```raku
sub f($x is raw) { my @a = $x; @a.elems }
say f(1..4);   # 4 (was 1)
my $s = [1, 2];
say f($s);     # 1: a Scalar argument stays one item
```

The compiler now records an `is raw` `$` parameter with the
decontainerizing ones, so neither the `@`-assignment nor `for` adds an item;
the bound value's own itemization decides. Landed in #21557.
