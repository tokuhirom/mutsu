# An escaping typed scalar's cell takes its constraint from the slot

When a typed `my` scalar's container leaves its slot -- bound to an `is rw`
parameter, or held by a List that a `for ... is rw` loop writes through -- the
cell it leaves in carries the variable's `of` constraint, so every later store
through it is still checked. That constraint was looked up by the variable's
name, a walk that could find a different, same-named variable's record.

It now comes from the declaring slot when the cell is that slot's own
container: the baked builtin constraint, nothing for a slot the code declared
untyped, else the slot's record in the running frame. `WrapVarRef` reads the
bake the same way. Debug builds assert that the slot and the by-name record
agree, the reading-side check ADR-21148 stage 1 asks for before the
`__mutsu_type::` records of local slots are retired (#21148).

The assertion found one disagreement on its first full run: a `.map` or
`.grep` block runs in the consuming frame's env, and its own untyped
`my $name` removed the enclosing `my Point $name`'s record, so a later
`$name = 'text'` in the routine was accepted. The inline loop now restores
the type record of every name its body declares, as it already restored the
binding itself.
