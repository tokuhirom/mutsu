# A nested BEGIN reaches its block's variables at parse time

A `BEGIN` in a block, a routine or a loop body of the program now runs when
the parser reaches it, even when it reads or writes the plain variables of
the scopes around it (ADR-20414). It runs over parse-time copies of those
variables, as a nested `BEGIN` of a `Str.AST` unit does (ADR-18342 amendment
1). What it leaves becomes the variables' static values, which every fresh
clone of the scope starts from, as on rakudo:

```raku
sub f { my $x; BEGIN $x = 5; $x }
say f(), f();                                       # 55
for 1, 2 { my $c; BEGIN $c = 7; print $c; $c = 0 }  # 77
```

A later `BEGIN` in the same scope starts from what an earlier one left. A
`BEGIN` that makes a closure capturing such a variable still waits for the
BEGIN-time prologue, since the closure would keep the copy.

Such BEGINs were the main reason a program's later BEGINs stayed in the
prologue. One nested `BEGIN` the loader refused held every one after it.
