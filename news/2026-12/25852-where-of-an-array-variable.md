# `my @a where …` checks the elements

`my Int @a where * > 1` and `my %h where …` refuse an element that the clause
does not accept, at the declaration and at every later store, as Rakudo does.
The clause used to be ignored (#25852).
