# `$x ~~ { s/a/b/ }` changes `$x`, and instances of a `Bag` subclass iterate

- A block on the right of `~~`, or as the condition of `when`, that writes its
  `$_` writes the variable or element matched. Matching a value against it dies
  with "Cannot assign to an immutable value" (#23643).
- A block called with the value of an operator (`b($y + 0)`) or of a method
  such as `.abs`, `.elems` or `.chars` cannot assign its `$_` (#23643).
- `for`, list assignment and `|` read the pairs of an instance of a `Set`,
  `Bag` or `Mix` subclass, and `.say` prints the subclass's name (#23644).
- `die ""` and `fail ""` keep their empty message instead of reporting
  "Unexplained error" (#23645).
- `CX::Warn.new(message => "x")` and the other control exceptions can be built;
  a thrown one reaches `CONTROL`, or dies with "control exception without
  handler" (#23645).
