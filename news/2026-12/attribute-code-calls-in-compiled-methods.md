# Methods that call a code attribute stay compiled

A method that passes its own attributes or accessor results to a code
attribute (`&!f($x, self.d, $!n)`) now runs as compiled code to its end. So
does one that drops the result of a call (`&!f($x);`) or makes a range of
integers as a value (`^$n`, `$a .. $b`, `$a ..^ $b`). Each of these used to
hand the rest of the method back to the interpreter on every call.
