# A nested operator candidate no longer holds later BEGINs in the prologue

An operator `multi` that a block or a routine declares (`multi sub
infix:<->(Int:D $l, 1) { ... }` inside a `sub`) used to be a BEGIN-time
prologue effect. Every later `BEGIN` of the unit was then kept in the
prologue.

The candidate is lexical to its scope. The loader already installs a scope's
operator family for a nested `BEGIN`'s run (`scope_operator_names`), so a
modelled nested candidate is no prologue effect any more (#20885).

One reason it had been one: a class that the scope declares after the
candidate must see it in its methods. A parse-time compose compiles those
methods without the scope's operators. Such a class is now left to its
run-time registration, like a class in a scope that binds a constant or a
sigilless term (`nested_parent_rebound`).
