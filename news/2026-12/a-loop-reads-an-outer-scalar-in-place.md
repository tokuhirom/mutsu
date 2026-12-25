# A loop reads an outer scalar in place

`$probe++ while $probe < $len`, where `$len` belongs to the enclosing routine
or is captured by a closure, called a helper and took a lock on every
iteration to read `$len`. The native loop now loads the variable's published
word directly and tests it for a small `Int`.

One iteration went from 18-24 ns to 1-2 ns, and from 9-10 ns to 2 ns once the
program has used a thread. The same loop over a local variable takes about 1
ns. Another thread's store is still seen by the next iteration (#17971).
