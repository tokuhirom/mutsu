# `say` of an endless `gather` prints its first 100 elements

`say gather loop { take $++ }` and `say (1, * × 2 ... 100)` never returned.
`.gist`, `say` and `note` now pull only the elements they show, as Rakudo does,
and end with `...`.
