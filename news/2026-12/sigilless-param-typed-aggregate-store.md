# Assigning through a sigilless parameter checks a typed Array's elements first

A sigilless parameter bound to a typed `@`/`%` variable treated the variable's
element type as its own scalar constraint, so a well-typed store failed and a
badly-typed one refilled the caller's array before throwing:

```raku
my Int @t = 1, 2;
sub tg(\v) { v = 3, 4 }
tg(@t);          # was: Type check failed in assignment to $\v; now [3 4]

sub tf(\v) { v = "no" }
try tf(@t);
say @t;          # was [no]; now [3 4], with X::TypeCheck::Assignment
                 # "Type check failed for an element of @t"
```

`SigillessAggregateStore` now checks each element against the aggregate's own
element type before `Array.STORE` / `Hash.STORE` replace its contents, as
rakudo does, and the store that re-seats the filled aggregate under the
sigilless name no longer checks the whole Array against the element type the
alias carries for its element stores (#20802).
