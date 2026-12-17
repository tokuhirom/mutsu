# A `where`-constrained multi method call costs a third less

Two changes to calling a multi method whose winner has a `where` clause:

- The dispatch already ran the winner's `where` clauses against the arguments, so the winner now
  binds on the method fast binder, as a sub's verified winner already did. A clause whose match
  is the `$/` the body reads (a regex) still binds on the general path.
- A clause that only compares an `Int` argument with an `Int` literal (`where * > 0`,
  `where 0 <= *`, `== !=` too) is answered by one compare instead of running it as code, unless
  the program declares an infix operator of its own.

Raku++'s `multiwhere` kernel went from about 34k to about 23k instructions per call.
