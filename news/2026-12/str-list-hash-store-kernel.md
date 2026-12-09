# Filling a hash from a list of keys runs as a loop kernel

`my %h; %h{$_} = 1 for @keys` now runs natively: a `Str` list loop kernel
stores each element keyed by the item, read in place from the list. Until now
the `Str` list kernel could only key a hash element's `++`/`--`, and a `for`
over an Array, which iterates the array in place, never reached the list
kernel at all. The array's own items are now handed to the kernel when the
loop body cannot change any array (no positional store, push, by-name element
store or sub call). A bail resumes the in-place loop at the item it could not
finish.

On #7549's create shape (200 keys stored into a fresh hash, 2000 times;
release build, median of 11 paired runs) mutsu goes from 0.075 s to 0.031 s,
where rakudo takes 0.062 s. The issue's copy shape (`my %h = %g`) was already
ahead (0.021 s vs 0.081 s), so both of its shapes now beat rakudo.

Profiling the shape also showed where its gap was: the store itself was
already cheaper than rakudo's, and the per-iteration cost of the generic `for`
driver (about 830 instructions of binding and bookkeeping around each body run)
was most of it.
