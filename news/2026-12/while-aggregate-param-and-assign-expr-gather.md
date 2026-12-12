# `while -> %r` binds afresh, and `(@a = gather { ... })` stores its elements

DBIish's SQLite tests (a whitelisted battery) failed on `main` in two ways:

- `allrows(:array-of-hash)` is `while self.row(:hash) -> %r { take %r }`.
  `while COND -> %r` lowered to one `%r` declared outside the loop and assigned
  at the top of each iteration, so every `take %r` handed out the same Hash, and
  each row overwrote the last. The aggregate parameter is now a bound
  declaration in the loop body, fresh on every iteration, as a signature binds
  it.
- `ok (@results = $sth.allrows)` stored nothing. An `@`/`%` assignment in
  expression position coerced a not-yet-run Seq (a gather, a `.map`) by reading
  its stored elements, of which there were none yet. It now reifies the Seq
  first, as the statement-form assignment always did.

Both DBIish files pass again (#21365).
