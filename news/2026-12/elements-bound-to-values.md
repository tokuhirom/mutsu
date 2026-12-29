# Elements bound to a variable without a container, and to a Proxy

- `my $l := (1, 2); @z[0] := $l; @z[0] = 9` is refused. It replaced the value of `$l`, and with
  `my $l := @v` the elements of `@v`. The same holds for hash elements, rows, slices, captured
  variables and `Array`/`Hash` subclasses.
- `%z<a b> := (1, 2)` makes both entries refuse an assignment.
- `@z[1] := ($v, $w)` binds the whole list to the element, not `$v`.
- `say (@a[0] = 5)` of an element bound to a Proxy answers what `FETCH` returns; `@a>>++`,
  `.value++ for %a` and `.value = 3 for %a` run `STORE`; `for %a -> $p { say $p }` prints the
  value.
- `$y := v; $y = 9` and `$!y := v; $!y = 9` are refused when `\v` names an array or a hash.
