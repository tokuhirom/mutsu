# The block of a `for`, `given`, `if` or `while` has an `@_` of its own

- `for 1, 2 { say @_ }` prints `[1]` and `[2]`: a block that reads `@_` takes
  `*@_`, and the statement passes it the element, the topic or the condition.
  An `else` block gets the last condition. A block that comes after a read of
  the `@_` of the routine still reads that one.
- A routine whose blocks alone read `@_` takes no argument.
- `for @x -> *@a` keeps an element of an Array whole, as `**@a` and `+@a` do;
  the elements of a List are flattened by `*@a` and opened by one level by
  `+@a`.
