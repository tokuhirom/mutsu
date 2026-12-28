# A single Seq argument can stay unread

Passing a deferred `.map`, `.grep` or `gather` to `sub f(+@a)` now
binds a cached List view. Reading `@a[0]` runs the producer just far enough
to get the first element. The caller can read the same prefix again without
repeating its effects. An untyped `+a` keeps the Seq, and `+@a is copy`
still collects the elements into an Array (#24307).
