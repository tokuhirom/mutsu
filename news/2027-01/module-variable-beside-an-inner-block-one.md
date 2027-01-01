# A module's `$n` after an inner block with its own `$n`

In `sub f { { my $n = 9 }; $n++; $n }` of a module the last two `$n` are the
module's variable. When the program that called `f` had a `$n` too that one of its
closures read, they were the program's; the same happened to arrays and hashes.
Also, `temp $n` in a module file without a `package` gave its old value back to
the program's `$n`, and the type of a program's `my Str $n` was checked when a
module stored into its own untyped `$n`.

v2.0.0 and v2.1.0 are affected.
