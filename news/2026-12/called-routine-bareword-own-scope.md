# A routine reads its own scope's `constant`, not its caller's

A routine that runs on the typed tier (TRIR) and names a `constant` or a type
by a bareword read a same-named one of the code that called it:

```raku
constant K = 'file';
sub k(Int:D $a) { K }
{ my constant K = 'block'; say k(1) }   # said "block"; now "file"
```

The same happened to an imported `sub` or `multi` whose module and importer
both declare the name.

A TRIR routine has no `env` frame of its own, so its by-name lookup took the
caller's frame for the routine's. The compiler now settles such a name in the
routine's lexical scope, as it does for the bytecode body: a constant with a
compile-time value and a lexical type are compiled in, and a routine that reads
any other enclosing sigil-less binding stays off the tier. A name left to run
time is looked up from an empty frame of the routine's own.
