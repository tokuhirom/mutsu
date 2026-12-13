# A role mixed into a type object keeps the class's own `Str`

`(C but R).Str`, `~(C but R)` and `"{C but R}"` rendered the gist `(C+{R})`
even when `C` declares `method Str`; rakudo calls `C`'s `Str`. The mixin
dispatch answered `Str` on a mixed type object with the gist before looking
for a user method. It now dispatches to the base class's own `Str` or
`Stringy` first, with the mixed type object as `self`, the way it already did
for `gist` (#21589).
