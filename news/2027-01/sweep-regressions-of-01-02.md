# Loops over `.list` of an item, slices of a Seq, and hand-built attributes

Regressions that the ecosystem sweep of 2027-01-01 found:

- `for (%h{$id}:delete).list { ... }` in a method that runs often went over the
  deleted array as one item instead of over its elements. The same held for
  any `.list` of an array or list that an element in parentheses or a method
  answers as an item (EEL).
- A slice of a `Seq` bound to a variable, `$seq[@positions.map({ $_ })]`,
  answered `Nil` for a position that sits in a variable. Fractions and nested
  lists among the positions work there as well (Iter::Able).
- The `:type` of a `@` or `%` attribute that is built with `Attribute.new` names
  the container, not the elements: a `%!h` of `:type(Hash)` takes any value
  (Red).
- `Supply.interval` hands a user's scheduler the seconds as they were given.
  They were turned into `Num`s, which rounded the time of a virtual clock, so a
  first tick could come too late (Concurrent::Progress with Test::Scheduler).
- `nqp::getcp_s` is there: the codepoint of a grapheme, or a negative number of
  its own for a grapheme of several codepoints (Selkie, Selkie::UI,
  App::Moneymoor).
