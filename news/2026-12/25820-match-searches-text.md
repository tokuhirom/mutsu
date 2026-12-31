# `m//` searches the text of a list, and enum keys hide a constant ahead

- `(1, 2) ~~ m/1 \s 2/` matches, as in Rakudo: `m//`, `m:g//` and a regex that
  stands alone (`m/a/`, `so /a/`, `if /a/`) search the text of a list, a hash or
  a set as a whole. `~~ /a/` and `when /a/` still ask the elements.
- `constant tt = 9; { say tt.Int; my enum H (tt => 42) }` prints 42: a key of an
  enum of the scope hides a constant or a `\tt` further out from the start of
  that scope.
- `"a" .. ("abc" but "3")` ends at `"abc"`. Only an end of one character is
  replaced by the string mixed into it.
