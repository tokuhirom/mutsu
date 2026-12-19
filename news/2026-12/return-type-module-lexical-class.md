# An exported sub's return type can be its module's `my class` again

Since the fix for #22631, a return-type check whose spec was resolved in the
routine's own scope ran CORE-pinned, so a bare type name could not be
re-aliased by the caller's `my class`. The pin also switched off the lookup that
lets a module's own lexical class (`my class MethodVault`) match from the
caller's side, so hide-methods' `hide-methods` died with "expected
MethodVault:D but got MethodVault" when its value came out of a
`$lock.protect` block. That check now uses its own pin, which only stops the
caller's re-aliasing.
