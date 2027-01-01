# A block as a subscript runs once in an assignment, and classes derived from `Proc` run programs

- `@a[{ ... }] += 5`, `(@a[{ ... }] = 5)++`, `@a[0][{ ... }]++`, `@a[{ ... }] .= succ`
  and `temp @a[{ ... }] = 9` called the block two to four times. They now call
  it once, with the length of the array, as Rakudo does.
- `class P is Proc { }; P.new(:out)` died in the assignment to `$!out`, and the
  exit code of a program that such an object ran was lost (`.exitcode` was
  always 1). Both work now, and sinking such an object after a failed program
  throws `X::Proc::Unsuccessful`.
