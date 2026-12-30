# `temp` in a `gather`, `map`, `grep`, `sort` or `first` is taken back

- `my @r = gather { temp $x = 9; take $x }` left `$x` at 9 after the gather. The variable now gets its old value when the body ends or dies, and keeps the temporary one while a lazy gather waits for its next `take`.
- The block of `map`, `grep`, `sort` and `first` gives a `temp` or `let` variable its old value after each call.
- A nested block or `try` with a `temp` in it that is stopped by a `take` goes on where it was. It started over, so the same `take` ran twice.
- `temp e = 9` in a gather works for a sigilless `e` from outside of it.
- A `let` in a gather looks at the value the body ends with: `gather { let $x = 9; take 1; "a".uc }` keeps the 9.
