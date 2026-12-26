# Anonymous subs that end with a call are faster to call

`my &f = sub ($n) { g($n) }` took the full call frame because its last statement
is a call. It now takes the light one, and so does an anonymous sub that reads
an array or hash of the class or package body it is written in, and a block that
passes an element to a routine (`f(@a[$i])`).
