# One feature in a file no longer slows the rest of the program

Some features switched the compiled code off for the whole program, because a
fast path asked "did this ever happen?" instead of "does it concern this name?"
(ADR-23783 D1). They now concern only the names and routines they touch:

- `use Test` (and any source text with `CALLER::LEXICAL`): a loop over a small
  sub call took 160 ns a round instead of 4.
- An operator of a new name, such as `sub infix:<+++>`, also from a module: 470.
- A method call on an object of a class with a twigil-less `has $x`: 290.
- One `atomicint` variable: 100.
- `EVAL` or `$CALLER::` anywhere in the file: `$p.y = $i` in the loops of
  other routines took 3,300 ns instead of 570.

An own `infix:<+>`, or another operator the compiled code runs by itself, still
turns the compiled arithmetic off for the program.
