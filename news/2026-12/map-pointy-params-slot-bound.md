# Inline `.map` loops seed a pointy block's parameters into its slots

An inline `.map` loop runs its callback in the consuming frame's environment.
For every element it bound each of the callback's parameters there by name,
and the recompiled body read them back by name too (`-> $i, $p { $i + $p }`
compiled to two by-name reads).

When the body cannot reach a parameter by name (#22907), the loop-body compile
now gives each parameter a hidden local slot, and the loop seeds those slots
with the element group and skips the environment write. This covers plain
positional `$name` parameters with no type, trait, default or `where`, in a
body that passes the same slot-closure proof a `given` topic uses (ADR-19613:
no nested closure, `EVAL`, phaser or pseudo-package) and never writes a
parameter. The slots are hidden so that nothing pairs them with an enclosing
variable of the same name. `.grep`, `.first` and an `is rw` map still bind
the parameters by name and copy them into the slots.

This is ADR-22833 D4, which the first implementation had set aside because a
mutating method call on a parameter reads it by name; that call only compares
the name's binding before and after, so it is unaffected.
