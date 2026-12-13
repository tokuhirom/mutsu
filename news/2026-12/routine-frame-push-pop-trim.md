# Routine calls spend less on pushing and popping their frame

Every sub call pushes a routine frame and pops it on return. Three parts of
that bookkeeping did work that almost never changes the answer:

- Finding the frame's lexical package first took two `RwLock` reads to see
  that no module package table had anything in it. That "both empty" answer
  is now remembered for the unit-scope epoch it was seen under. The tables
  only grow, and every insert bumps the epoch.
- The pop moved the whole frame out of the stack only to drop it. A return
  now truncates in place and reads just the two fields it needs.
- The language-revision check on push is now an inlined flag test. A call
  into a frame that wrote no names of its own also skips the write-log filter.

On `bench-tak` and `bench-fib` without the JIT this is 2.4% and 3.0% fewer
instructions.
