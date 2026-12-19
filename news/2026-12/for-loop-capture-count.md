- `for` with positionals before a capture (`-> $a, $b, |c`) now hands the block one element per
  iteration, as rakudo does for a signature whose count is Inf: `-> $a, $b, |c` dies with
  "Too few positionals", and an optional `$b?` stays unbound. It used to take chunks of two
  (#22784).
