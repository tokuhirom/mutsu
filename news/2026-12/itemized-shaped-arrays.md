# A shaped array in a `$` container is one item

- `my @a[3] = 1, 2, 3; my $x = @a;` keeps the array as one item: `[$x]` and
  `flat($x, 4)` do not take it apart, `for $x` runs once, and `.raku` ends with
  `.item` (#24916).
- `%m //= 5` and `@l ||= 5` store nothing when they keep the variable, so they
  no longer fail on a `Map`, `Set` or `List` variable.
- `my Array %h; %h.push("a" => 5)` makes `a => [5]`, and `my Array[Int] %h` a
  typed Array.
- `my %h is default(7); %h<c>[0] = 1` stores the element instead of dying.
- `BIND-KEY` called by a method of a `Map` subclass throws `X::Bind`.
