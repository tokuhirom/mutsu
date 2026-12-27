# Short loops compile cheaply first

A loop body used to go straight to the JIT's optimizing tier once it was warm, which costs several
million instructions: more than a loop of a few hundred iterations ever earns back. It now compiles in
the fast tier first, as small routines already did, and again in the optimizing tier after 1,000
iterations. A loop over a range knows how long it will run, so a long one goes to the optimizing tier at
once. A loop that a kernel can run natively as a whole now tries that again after 16 iterations, not only
after 256.

`method-call` as a whole takes 14.1 ms instead of 15.7 ms on one machine, and `bench-index-store` 39.8 ms
instead of 44.1 ms. A loop that moves up keeps the code of both tiers, a few KB each.

The released binaries also lay out the functions that short scripts with subs, classes and loops run next
to each other, not only those of `say "hello"`. Such scripts finish 1 to 1.4 ms sooner, and `say "hello"`
keeps 36 MB of memory resident instead of 44 MB.
