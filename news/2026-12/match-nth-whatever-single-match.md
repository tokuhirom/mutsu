# `.match(:nth(*))` returns the last Match, not a List

`"a1b2c3".match(/\d/, :nth(*))` answered a one-element `List` holding the last match, while
`:nth(*-1)` and an integer `:nth` answered the `Match` itself (#21238). `.Str` happened to agree,
but `.from`, `.^name` and a smartmatch against `Match` did not.

The check for an `:nth` that selects a single match (`is_single_nth`) knew integers but not `*`.
It now counts `*` (the last match) too, so every `:nth` spelling that names one match returns that
Match, as on rakudo.
