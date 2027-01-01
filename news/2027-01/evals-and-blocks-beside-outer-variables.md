# `EVAL`, regex code and `try` in a routine with its own `$n`

In `class C { my $n = 1; method f { my $n = 5; … } }`, code in `f` that runs in a
unit or block of its own could read and write the class's `$n`, not the one of
`f`. This happened in an `EVAL`, in a code block of a regex or of `s///`, in `try`
and `gather`, and in parameter defaults and `where` clauses of a nested `sub`. The
same happened when the `my $n` stood in an inner block, such as `if`, `for` or
`do`, and when the outer `$n` was a variable of a `module`, of the file or of
another `sub`.

Two more cases are fixed. `(1, 2).map({ EVAL q[$n] })` in a `sub` of a module died
with `Variable '$n' is not declared`. In a method that stands in a block of a class
body, `if 1 { my $n = 4 }; $n` answered the variable of the ended block.
