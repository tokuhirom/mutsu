# Generated scalar accessors return a bare Seq

A `Seq` passed to a scalar attribute during construction now reads back as a
bare `Seq` through the generated accessor, matching Rakudo:

```raku
class D { has $.x }
say D.new(x => (1, 2).Seq).x.raku; # (1, 2).Seq
```

The attribute still stores the itemized value, so a direct `$!x` read and an
`is rw` accessor retain their Scalar container. The generated accessor
deitemizes Seq and List values on both the normal dispatch and the cached VM
accessor path.
