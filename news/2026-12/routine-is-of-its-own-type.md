# A routine is of its own type, and `Pair.new` keeps an anonymous scalar

- `&abs ~~ &abs.WHAT` and `&f.isa(&f.WHAT)` are True. The type object of a
  routine with a return type or a core trait (`Sub+{is-pure}`,
  `Sub+{Callable[Int]}`) did not accept the routine it came from.
- `5.isa(&abs.WHAT)` answers False; it died with "Cannot resolve caller isa".
- `Pair.new('k', my $ = 1)` keeps the container, so `.value = 4` writes it, as
  `k => my $ = 1` does. A list in such a container is an item:
  `(k => my $ = (1, 2)).raku` is `:k($(1, 2))`.
- `EVAL 'PDG.new; my class PDG { }'` reports an illegally post-declared type,
  with `.post_types`, instead of an undeclared routine.
