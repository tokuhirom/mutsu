# A wrapped `Str` of a core type shows in `say`, lists and `join`

`Int.^find_method("Str").wrap(...)` changed `3.Str`, but `say 3`, `say (3, 4)`
and `(3, 4).join("-")` still showed the plain digits. The gist of a number or a
date is its `Str`, so the wrapper now answers there too, also for the elements
of nested lists and hashes. In the same way `callsame` in a wrapper of
`List.gist` or `List.Str` shows the lists inside the list through the wrapper.
