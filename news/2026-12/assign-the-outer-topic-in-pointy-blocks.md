# A block with a written signature can assign the `$_` around it

A block with a parameter has no `$_` of its own, so `$_ = 3; given 5 -> $a { $_ = 8 }` leaves 8 in `$_`. mutsu dropped the assignment for `given`, `with`, `without` and `for`, and refused it when the parameter was typed, copied or a sub-signature (#24094). `if` and `while` were right already.

The `given` op bound the topic to `$_`, let the parameter read it, and put the outer `$_` back twice: after the parameter and again after the block. It now hands the topic to the parameter only and leaves `$_` alone. A `for` loop puts the outer `$_` back only when its block owns one (`ForLoopSpec::owns_topic`). A `LAST` phaser of a loop with parameters sees the outer `$_` too.
