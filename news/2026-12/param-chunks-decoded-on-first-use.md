# A cached module's parameter code is decoded when a call first needs it

A parameter's `where` clause, default and shape are compiled once into
chunks (ADR-0133), and a precompiled module stores them with its bytecode.
Loading the module decoded every parameter's chunks, about 1M instructions
for `Test`. Most of them belong to routines the program never calls (#19821).

A parameter slot read from the cache now keeps its chunks encoded, together
with the symbol table of the compile they came from. They are decoded the
first time the binder needs them. A slot holding encoded chunks counts as
filled, so nothing compiles them again.

On a non-incremental release build, the precompiled-unit decode of
`mutsu -e 'use Test'` drops from 4.8M to 4.0M instructions.
