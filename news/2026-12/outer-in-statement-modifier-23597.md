# `OUTER::` under a statement modifier names the enclosing block's outer scope

- `my $d = 3; { $OUTER::d = 5 if 1 }` died with "Cannot modify an immutable Nil value",
  and `{ $OUTER::d if 1 }` read `Nil`: the modifier counted as a scope. `if`, `unless`,
  `with`, `while` and `until` modifiers open none now, as in Rakudo.
- A block or routine ending in `$OUTER::d = 8` (also `@OUTER::d`, `$CALLER::d`, ...)
  returns the assigned value instead of `Any`.

(#23597)
