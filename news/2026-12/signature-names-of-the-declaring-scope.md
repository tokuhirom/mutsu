# A signature's defaults and `where` clauses read the names of their own scope

A parameter's default or `where` clause that names a `my \v` or a `my &v` read
the one of the block that called the routine (#24655):

```raku
my \v = 1;
sub f($x = v) { $x }
{ my \v = 2; say f() }     # 1, was 2
```
