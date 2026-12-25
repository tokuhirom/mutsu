# Imported multis with `UInt` or `where` candidates skip the resolution

A `multi` family whose winner depends on a value (`UInt:D $d`, `Int $n where * > 9`)
now remembers its winners when they come from an imported module, as it already did
for candidates of the calling file (#22600).
