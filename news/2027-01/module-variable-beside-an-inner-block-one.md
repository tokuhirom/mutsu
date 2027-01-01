# A module's `$n` after an inner block with its own `$n`

In `sub f { { my $n = 9 }; $n++; $n }` of a module the last two `$n` are the
module's variable. When the program that called `f` had a `$n` too that one of its
closures read, they were the program's; the same happened to arrays and hashes.
Also, `temp $n` in a module file without a `package` gave its old value back to
the program's `$n`, and the type of a program's `my Str $n` was checked when a
module stored into its own untyped `$n`.

v2.0.0 and v2.1.0 are affected.

Two more cases of the same kind are fixed. A closure or `sub` of the program
that a module keeps in an attribute and calls from a method (`&!cb()`) now reads
and writes the program's variables, not the module's of the same name. And
`%c = a => "x"` in a routine of a loaded module refuses the `Str` when the
module declares `our Int %c`.

After the first `start` of a program, a module's `@a[0] = 3`, `@a.pop` or
`for ^300 { @a[0] = $_ }` reaches the module's `@a`, where it went to the
program's array of that name. A `.map` block of a module routine that declares
its own `my @a` no longer writes it into the outer one.
