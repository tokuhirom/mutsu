# `@a ,= 3` warns that the array will hold itself

`$x ,= 3`, `@a ,= 3` and their `xx=` forms store a list that contains the
variable's own container. rakudo warns about this while it compiles; mutsu now
prints the same warning. `no worries` turns it off, and `use fatal` makes it an
error.
Its context line is cut to forty characters on each side, also for the other
compile-time warnings.
