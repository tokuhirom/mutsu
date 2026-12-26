# A bare core routine name is refused, and a loop's closure keeps its alias

Small differences from rakudo 2026.11, found by comparing one-line programs.

- `my $x = reverse;`, `say chars;`, `(1, index)`: a core routine's name with
  nothing after it was the name as a string, or a call that died when it ran.
  It is a compile-time error now, as in rakudo: `X::Obsolete` for the words Perl 5
  programs use that way, "may not be called without arguments" for `any`, `set`
  and the like, "Calling chars() will never work" for the others. `use isms`
  allows the first group.
- `for ^2 { my $v = 3; my $y := $v; @c.push({ $y }); $v = 9 }`: the closure kept
  3. A `:=` alias of a variable that the loop's body declares now stays that
  variable's container in a closure, also under `given $v -> \y`, `if` and
  `while`.
- `while $v -> $y { @c.push({ $y }) }`: every closure saw the last value of
  `$y`. Each iteration has a parameter of its own.
- `given "a5" { when * ~~ $rx { say $0 } }`: a match in a block sets `$/` of the
  scope around it also when the regex is in a variable.
- The exception of a `use` of a missing module in an `EVAL` does `X::Comp`.
- `m(any(1.5))` with no candidate for the value names the value's type and not
  `Junction` in "Cannot resolve caller".

`RAKU_EXCEPTIONS_HANDLER=JSON` prints the type name of an exception with a role mixed in, takes the message from `method message`, and leaves out private attributes.
