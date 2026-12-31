# Branches and loops keep the names they declare

Three cases where a name declared in an inner scope was mixed up with the outer
one of the same name:

- A closure made in a sub that an `if`, `unless` or `given` body declares closes
  over the body's variables. `my $v = 1; if 1 { my $v = 5; sub g { (1, 2).map({
  $_ + $v }) }; say g }` prints `(6 7)`; it read, and wrote, the outer `$v`.
- `my role R` in a branch, a loop, a closure or a routine no longer replaces the
  `R` around it.
- A `proto` in the body of a `for` calls its candidates; it answered `Nil`. One
  that hides an outer routine from a `for` or `while` body is no redeclaration.
