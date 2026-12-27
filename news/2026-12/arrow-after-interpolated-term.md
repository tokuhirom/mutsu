# `"$s->x"` is refused, and an outer `CATCH` resumes a `gather`

- `->` right after an interpolated variable, as in `"$s->x"` or `"@a[0]->[1]"`,
  is a compile-time `X::Obsolete`, as in Rakudo. mutsu took it for text. Write
  `"$s\->x"` or `"{$s}->x"` for the text, and `.x()` or `[1]` for the call
  (#24894).
- `.resume` in a `CATCH` around the code that pulls a `gather` goes back into
  the body of the `gather`: `CATCH { default { .resume } }; my @g = gather { die
  "o"; take 1 }` stores `[1]`. Before, the exception ended the `gather`
  (#24895).
- The text next to an interpolation in a `<<…>>` word is a number too when it
  looks like one: `<<$s-1>>` answers `("x", IntStr.new(-1, "-1"))`.
