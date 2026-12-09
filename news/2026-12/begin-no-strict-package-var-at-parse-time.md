# A BEGIN that writes a `no strict` package variable runs at parse time

Under `no strict`, an undeclared variable is a package variable, which rakudo
auto-declares where it is first used. A `BEGIN` that reaches one now runs when
the parse reaches it. That holds at the program's top level and in a block or
routine. Before, such a `BEGIN` stayed in the BEGIN-time prologue and held back
every compile-time effect after it (ADR-20414 B1, #20166).

The parser now tracks where `no strict` and `use strict` are in effect, scope
by scope. Under `no strict`, the parse-time run treats a variable that nothing
declares as a package variable. The run reads and writes that variable by
name. It starts from what an earlier `BEGIN` left in the package store, and
what it leaves goes back to the store. The program and later `BEGIN`s
therefore see the same variable.

```raku
no strict;
BEGIN { $n = 1 }
BEGIN { $n++ }
say $n;     # 2, as on rakudo
```

A variable the unit declares is still the unit's lexical. Inside a package
body, the `BEGIN` stays in the prologue.
