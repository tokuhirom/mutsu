# Seq.ACCEPTS's consumption and the renderers' nested reads are registered

The last method-name tests in the Seq consumption guard are gone.
`Seq.ACCEPTS` against a list-like topic consumes both sides as `.List`; that
is now a *call touch* (`method_table/seq_touch_call.rs`) that sees the call's
arguments in `consume_seq_for_call`, registered by the owner a `Seq` resolves
`ACCEPTS` to. `raku`, `gist`, `Str`, `Stringy` and `flat` reify a nested
not-yet-run `.map`/`.grep` Seq before reading; that is a *nested read* there,
registered on the owner that declares the protocol (`Mu.raku`, `Any.flat`),
since it applies to any receiver. Unit tests pin both against the method
table and the Rakudo oracle. ADR-21132 slice 3, part of #11276; behaviour is
unchanged.
