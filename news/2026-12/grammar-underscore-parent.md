# `grammar G is _Parent` keeps its parent

`grammar W is _A-B { }` dropped `_A-B`: the grammar declarator took an `is NAME` as a parent only when
the name started with an uppercase letter or `::`, and read anything else as a trait, so the
grammar defaulted to `Grammar` (#21410). That left the US-ASCII distribution's
`grammar US-ASCII is _US-ASCII` with none of its tokens.

The class declarator already treats any `is NAME` that is not a built-in trait and has no argument
as a possible parent, which registration resolves or hands to a user `trait_mod:<is>`. The
grammar declarator now follows the same rule through the same list of built-in traits.
