# `try require M <&f>` keeps its import after the `try`

```raku
try require ::('Telemetry') <&infix:<->>;
my $a = Telemetry.new;
say (Telemetry.new - $a).^name;   # Telemetry::Period (was a dispatch error)
```

Since a `require` below the unit's top level binds its listed symbols as
lexicals of its scope, the statement form `try require ...` bound them inside
the `try` region, which is a scope of its own, so they were gone once the
`try` ended. `try` takes a statement there, not a block: the import belongs
to the scope holding the `try`. The `require` call still runs inside the
region, so a missing module is trapped as before, and the bindings follow it.
This fixes the Bench distribution's `t/basic.t` and `t/telemetry.t`, which
open with `(try require ::('Telemetry') <&infix:<->>) === Nil`. Closes #22150.
