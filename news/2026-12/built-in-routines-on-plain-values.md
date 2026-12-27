# Built-in routines called on plain values cost less

`defined $s`, `abs($x)`, `chr($n)` or `substr($s, 1)` first asked every cache a
user's routine of that name could be in, and then copied the arguments out for
code that handles lists. A call that has reached the built-in routine once now
answers from the values directly when they are plain numbers or strings, unless
a routine of the same name has appeared since. `defined` does so for undefined
values, objects, arrays and hashes too.

`elems`, `end`, `keys`, `values`, `kv`, `pairs` and `reverse` called as
routines on a plain array or hash (`keys(%h)`) now cost about what the method
call (`%h.keys`) costs; they looked the routine up by name every time.

Compiled methods make these calls themselves. Before, a method that called a
string function such as `substr` left its compiled form there every time.
