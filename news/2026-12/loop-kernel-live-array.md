# A loop that reads and stores one array runs as a loop kernel

`for 0 ..^ @a.elems -> $i { @a[$i] = @a[$i] + 1 }` declined its loop kernel: a kernel reads
an array through a view resolved at entry, and a region never both read and stored one array,
so that a rerun of a bailed iteration could not read its own earlier store.

Such an array is now "live": its reads ask the stored node the run resolved, as it is at that
moment (a store may grow it, so it has no view), and the loop is admitted only when the array's
one store is the last thing an iteration does. An iteration can then bail only before its store,
and the generic rerun sees the array as the iteration found it. Raku++'s `arraypush` kernel runs
all three of its loops natively.
