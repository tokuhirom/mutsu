# Sub calls and plain arithmetic spend less on bookkeeping

Every sub call pushes a routine frame and pops it on return. Parts of that
bookkeeping did work that almost never changes the answer:

- Finding the frame's lexical package first took two `RwLock` reads to see
  that no module package table had anything in it. That "both empty" answer
  is now remembered for the unit-scope epoch it was seen under. The tables
  only grow, and every insert bumps the epoch.
- The pop moved the whole frame out of the stack only to drop it. A return
  now truncates in place and reads just the two fields it needs.
- The language-revision check on push is now an inlined flag test. A call
  into a frame that wrote no names of its own also skips the write-log filter.

Several probes that run on every arithmetic op, boolification, typed bind or
call (is a user `infix:<+>` in scope, is this value a lazy `Seq`, is it a
`Scalar` item, does the frame's activation bind this routine) now answer
their common case with an inlined emptiness or tag check, and only call the
full probe when it can matter.

Without the JIT, `bench-fib` runs 6.2% fewer instructions, `bench-tak` 4.7%,
`bench-mandelbrot` 4.1% and `debug-guard` 3.2%.
