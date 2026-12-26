# A token reads the variables of the scope it is declared in

A `token`, `rule` or `regex` no longer reads the variable of the same name of
the block that starts the match (#24629):

```raku
my $b = 7;
grammar G { token TOP { $b } }
{ my $b = 8; say so G.parse("7") }    # True, was False
```
