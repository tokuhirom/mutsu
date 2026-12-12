# A parse-time BEGIN reaches a lexical enum value by its qualified name

A `BEGIN` after a `my enum` the parse made now reaches the enum's values by
their qualified names (`G::q`) as well as their short ones, so it runs at
parse time instead of waiting in the prologue (#20778, ADR-20414):

```raku
my enum G <p q>; BEGIN say G::q.value; 1 +;   # prints 1, then the syntax error
```

The scope records each value under both names. The run binds the qualified
one as a plain env entry, as the declaration's run does. A nearer scope that
declares its own `G` hides the outer enum's qualified names.
