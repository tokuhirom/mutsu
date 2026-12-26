# A routine's own `my subset` or `my enum` hides the file's type of that name

Since v2.0.0 the name meant the subset of the file (#24664):

```raku
my subset S of Str;
sub m { my subset S of Int; 3 ~~ S }
say m;      # True, was False
```
