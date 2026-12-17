# Method calls with Int, Num or Str arguments take the JIT's direct path

A JIT-compiled call site whose method is a method kernel can run the kernel
directly, skipping the site cache's generic lookup. Until now that direct path
only accepted arguments that were plain objects, so `$p.sh(1)` or
`$o.label('x')` went through the full lookup on every call.

The direct path now also accepts a plain `Int`, `Num` or `Str` argument whose
type is the one the site recorded. A container, an allomorph or a value of
another type still takes the generic path. In the Raku++ `objects-steady`
shapes (#22468), `$p.sh(1)` went from about 3,900 to 2,100 instructions per
call.
