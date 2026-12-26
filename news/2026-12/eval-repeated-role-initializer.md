# `does R(v)` finds its role in an `EVAL` that runs again

`my role doc { ... }` in an `EVAL` string declares a new role each time the
string runs. From the second run on, `$x does doc($arg)` in a sub or a trait of
the string died with "Unknown function: doc". The role is now decided when the
string is compiled (#24354).

An `EVAL` in a `.map` or `.grep` block that a routine of another package pulls
now compiles in the package the block is written in.
