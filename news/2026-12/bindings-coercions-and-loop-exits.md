# Elements bound to a read-only parameter are read-only, and other RakuLaws fixes

- `%h<a> := $v` and `my \b = $v` with a read-only parameter `$v` now refuse a
  later assignment. Before, the assignment replaced the element.
- `@o[0] =:= @o[1]` is true when both elements are bound to the same array or
  hash.
- `my Str(Num(S)) $x` takes a `Str` as it is, and a subset of `Str:D(Any)`
  refuses a coercion that gives a type object.
- `fail` inside a loop body runs the body's `LEAVE` and `UNDO` phasers.
- `state (@foo) = f()` calls `f` once.
- A block nested beside `our $d; { my $d; ... }` no longer replaces the inner
  `$d` by the outer one.
- `.tail` accepts any value that has a number of its own, as `.head` does.
- An unknown trait on a variable reports `.type`, `.subtype` and `.declaring`.
- A `constant` in a nested block of an `EVAL` is computed once.
- `.isa('Name')` finds a lexical class by the name the program gives it.
