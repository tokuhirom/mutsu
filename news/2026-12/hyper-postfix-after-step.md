# `@a»i` after `@a»++` goes down into the inner lists

A user-defined postfix, and `i`, applied with `»` to a nested list whose
elements stand in containers (after `@a»++`, or bound with `:=`) got an inner
list whole: `[4, [5, 6]]»i` ended in `0+2i` (#23670).
