# Blocks run by `.map`, `.grep` and `gather` keep outer variables apart

- Such a block may no longer write a read-only parameter of the routine it is
  written in: `sub f($n) { (^3).map({ $n = 1 }) }` dies when the sequence is
  pulled, as a direct call of the block does.
- A block that writes its own `$n` is no longer refused because the code that
  pulls the sequence has a read-only `$n`, and no longer resets that `$n`.
