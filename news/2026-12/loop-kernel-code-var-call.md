# A loop calling a routine through `my &h` runs on the loop kernel

A loop such as `my &h = &g; for ^$n { $s = h($_) }` called `g` through the
generic code-variable call on every iteration, so it ran about 80 times
slower than the same loop calling `g($_)` directly, which the loop kernel
compiles to a native call of `g`'s kernel.

The loop kernel now also admits a call through a `&h` slot of the frame
running the loop. When the loop starts, it reads the routine the slot holds
and calls that routine's kernel, as it does for a direct call. A kernel runs
no code that could rebind `&h`, and a loop body that assigns `&h` is not
compiled to a kernel, so every iteration calls the routine read at the start.
Blocks, multi dispatchers, wrapped routines and `|slip` or named arguments
keep the general path.

One million `h($_)` calls take 0.004 s instead of 0.38 s (rakudo takes
0.18 s) (#9912).
