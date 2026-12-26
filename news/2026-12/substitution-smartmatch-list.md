# `$x ~~ s:g/…/…/` answers a list

A substitution with `:g`, `:x` or several `:nth` places, matched against a
variable, answers the list of its matches. mutsu wrapped that list in an item,
so `my @m = ($x ~~ s:g/a/b/)` had one element and `for` ran once.
