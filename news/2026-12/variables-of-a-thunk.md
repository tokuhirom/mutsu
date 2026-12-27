# A variable declared left of `xx` belongs to the block around

`(state $x += 5) xx 3` and `(my $x += 5) xx 3` are `(5 10 15)`, not `(5 5 5)`: all repetitions
share one variable, and the code after them can read it. The same goes for a `state` variable in a
WhateverCode.
