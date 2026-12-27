# Naming a core type in a signature no longer rereads module sources

A program with `use Test` and a sub such as `sub f(Int $x)` read the source of
every used module at start, to learn the types they declare. That now happens
only when a signature names a type that neither the core nor the program has.
