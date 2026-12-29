# An inner enum over an imported one, junction keys of `:delete`, and more

- A `my enum` that takes the name of an imported type is now what that name
  means in every signature of its scope: a multi candidate, a return type, an
  attribute and a method. Before, `Way::P` was refused with "expected Way but
  got Way".
- `%h{any(1, 3)}:delete` and `@a[any(0, 2)]:delete` delete under each
  eigenstate; they deleted nothing. A list in such a junction is one key
  between braces.
- `<-nosuch>` dies at the end of the text too, not only before a character.
- The regex that a block or a routine answers is matched when its truth is
  asked: `$regex ~~ { $_ }`, `if identity($regex) { ... }`.
- `&[+](5, $date)`, `reduce(&[+])` and `produce(&[+])` move the date, as `+`
  does.
- `.new` of a subset of `Junction` or of a role, of an enum with a positional,
  and `Duration.new` of an undefined or complex number behave as in Rakudo
  (#25256, #25263).
