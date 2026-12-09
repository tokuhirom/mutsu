# A nested BEGIN calls a routine of its scope at parse time

A `BEGIN` in a routine, a block or a package body can now call a `sub` that its
scope, or a scope around it, declared ahead of it, while the parser runs it.
The routine is installed only for the `BEGIN`'s run and then taken out again,
so it stays lexical to its scope:

```raku
my $x;
sub f { sub g { 'inner' }; BEGIN $x = g() }
say $x;   # inner, though f is never called
```

Before, such a `BEGIN` was refused ("it calls g, which is neither core nor
reachable") and kept in the BEGIN-time prologue, where it held every later
`BEGIN` of the unit too (ADR-20414, #20166). A scope's routine that closes
over its scope's variables still keeps the `BEGIN` in the prologue.
