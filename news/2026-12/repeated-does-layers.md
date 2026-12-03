# A role mixed in again is a layer of its own

A second `does`/`but` of a role a value already does now composes the role again, as rakudo does (#20004). Before, mutsu merged it into the existing composition: `(1 but R) but R` was `Int+{R}` and kept the first layer's attribute values. Now it is `Int+{R}+{R}`, and the new layer's attributes start fresh:

```raku
role R { has $.d is rw }
my $x = 1 but R; $x.d = 3;
my $y = $x but R;
say $y.^name;   # Int+{R}+{R}
say $y.d;       # (Any)
sub t {}; &t does R; &t does R; say &t.^name;   # Sub+{R}+{R}
```

- **The value.** The second application wraps the mixed value in a new `Mixin` layer. A role that is not yet present still joins the existing layer, so the common case is unchanged.
- **Routines.** A routine's composition cell (ADR-11827) also records the layers around its own composition, so every alias of `&t`, its `.candidates` and its method objects see both layers.
- **Introspection.** The owner of a layered value is the value its layers are around. `.^roles`, `.^mro` and `.^attributes` walk every layer, outermost first.
