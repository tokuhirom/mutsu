# `for $l` after `$l := [1, 2]` loops over the elements

A `$` variable that is bound to a list has no container of its own, so a loop
over it runs once per element. mutsu saw that only for `my $l := …` in one
statement; after a later `:=` the loop ran once, with the whole list.

`@a[0] := $ = 4` binds the anonymous variable, so `@a[0]++` works.
