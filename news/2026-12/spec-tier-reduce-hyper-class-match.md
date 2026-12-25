# Compiled method bodies run `[*] |list`, `$obj ~~ Class` and `@a>>.sign`

A method body the specializing tier compiles (ADR-22989) now runs these
without going back to the interpreter's frame:

- `[*] |list` and `[+] |list` over `Int` and `Num` elements;
- `$obj ~~ Class` and `$obj !~~ Class` for an object of a class the program
  declares;
- `@a>>.sign`, and `abs`, `WHICH`, `Str`, `Num`, `Int`, `floor` and `ceiling`,
  over plain scalars;
- a built-in list method or a generated accessor called on what an expression
  answered (`$!v.stack.tail.derivatives`);
- `my $s = ...` and `$s = ...` when the value is an Array or a List.

An op the tier has no form for near the end of a `do` or `try` block no longer
keeps the whole body from being compiled. That was the case for the method of
`Math::NIntegrate` that evaluates the integrand: the trapezoidal run of the
1D-integrals benchmark takes 4.30 s instead of 5.24 s (median of 5 runs each,
interleaved).
