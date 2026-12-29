# `(do @a[0])`, `(%h<k> if $c)` and `quietly { $x }` answer the container

- As the argument of an `is rw` parameter, as the topic of a `for`, in a List and
  under `.VAR`, a statement in parentheses, `do`, `try` and `quietly` hand over the
  element or the slice that they end in. These writes died or were lost (#25518).
- A hash key that does not exist yet is created by the write, not by a read.
