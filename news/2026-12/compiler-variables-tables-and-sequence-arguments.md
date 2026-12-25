# `and` after a sequence argument, `"$code.(3)"`, and unknown `$?NAME`s

`say 1, 3 ... 9 and 5` printed `5`: an `and`, `or` or `andthen` after a sequence went into the
arguments. It now applies to the whole call, and a call with parentheses refuses it, as it does
without a sequence.

- A `$?NAME`, `@?NAME` or `&?NAME` that the language does not have is refused when the program is
  compiled; it was `Nil`.
- `"$code.(3)"`, `"$code()(3)"`, `"&f.(3)"`, `"&?ROUTINE.name()"` and `"&?BLOCK.arity()"`
  interpolate, and so does a method call after a constant (`"$?LINE.^name()"`).
- `=row`, `=column` and `=cell` outside a table are refused. The code after them was read as Pod
  and did not run.
- `$(&f)(1)` calls the routine in the item, and `reduce`, `produce`, `cross(:with)` and
  `zip(:with)` take such an item.
- `.raku` of a capture that holds an unread `Seq` shows its elements.
- `'&($f)'.AST` is a `Contextualizer::Item`.
