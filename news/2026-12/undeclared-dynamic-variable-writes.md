# Writing a dynamic variable that nobody declares dies

- `$*nope++`, `$*nope := 1`, `($*nope, $x) = 1, 2`, `@*nope[0] = 1` and
  `%*nope<a> = 1` throw `X::Dynamic::NotFound`, as `$*nope = 1` did. They created
  the variable, so a misspelled name went unnoticed (#25522).
- A closure that writes `$*x` after the scope that declared it has ended dies, too.
- `our $n` and `our @a` of the mainline are found and written as `$*n` and `@*a`
  when no caller declares one.
