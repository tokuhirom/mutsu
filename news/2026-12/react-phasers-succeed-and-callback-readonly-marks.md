# `react` block phasers, a stray `succeed`, and read-only parameters after a callback

- The block of a `react` runs its own `ENTER`, `LEAVE`, `KEEP`, `UNDO`, `FIRST`,
  `CATCH` and `CONTROL`. The block ends before the first event, so
  `react { LEAVE say "left"; whenever $s { ... } }` prints `left` first, as in
  Rakudo. Before, all but `ENTER` were ignored (#23463).
- `succeed` with no `when` or `default` body on the dynamic chain is a catchable
  `X::ControlFlow`, "succeed without when clause". Before, the nearest block,
  loop, `given` or `.map` took it silently, and `while 1 { succeed }` did not
  end (#23464).
- A variable that a callback declares under the name of an outer read-only
  parameter no longer makes the parameter writable: `.map`, `.grep`, `.sort`,
  regex code blocks and `EVAL` (#23433).
- A sequence whose closure ends in a variable stops at its endpoint:
  `(1, { my $n = $_; $n++; $n } ... 4)` did not end.
