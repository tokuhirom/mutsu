# A multi's `where` reads the variables of its own scope

Choosing a multi candidate evaluated its `where` clause with the variables of
the block that makes the call (#24697):

```raku
my $v = 1;
multi f(Int $x where $x > $v) { "big" }
multi f(Int $x) { "small" }
{ my $v = 9; say f(4) }     # big, was small
```
