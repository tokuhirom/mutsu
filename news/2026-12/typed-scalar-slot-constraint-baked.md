# A typed scalar slot's constraint is baked into the code

A store into a typed `my` scalar (`my Int $x`, `my str $s`) read its
constraint from the running frame's `__mutsu_type::` record on every store
that was not served by a native fast path. The record is the run-time copy
of what the declaration said, and for a plain builtin type that text never
changes, so it is now baked into the compiled code (#14702).

A plain-scalar slot whose declaration in the chunk spells a plain builtin
type (no smiley, coercion or parameterization) keeps the constant's index on
its binding descriptor. Its constraint readers answer from it while the
declaration site's run-time fact holds: nothing shadows the name with a user
type, a `::T` capture or a package alias. Everything else reads the record as
before: a slot declared twice (sibling blocks sharing the slot), a trait, an
untyped declaration beside a typed one, a `:=` rebind of the slot here or in a
nested closure, and a chunk that looks lexicals up by a run-time name
(`EVAL`, `::('$x')`, pseudo-packages). Debug builds assert at every baked read
that the record agrees.

This is the slot-addressed home the local-slot `MetaNs::Type` keys need
before they can be retired (#21148).
