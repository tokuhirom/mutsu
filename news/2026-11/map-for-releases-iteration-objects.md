# A `for` over `.map` releases each iteration's object

A streamed `for` loop kept every value produced by `.map` or `.grep` in its
buffer until the loop ended. An object produced for only one iteration could
therefore not run `DESTROY` before the next iteration, even after a garbage
collection request.

The loop now removes each value from the stream buffer when it binds that
iteration. The consumed Seq stays consumed after the loop, as in Rakudo;
explicitly cached sequences still retain their values for rereading.

Fixes #19641.
