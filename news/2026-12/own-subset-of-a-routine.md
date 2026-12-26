# A routine's own `my subset` or `my enum` hides the file's type of that name

For a day the development version took the name for the subset of the file
(#24664):

```raku
my subset S of Str;
sub m { my subset S of Int; 3 ~~ S }
say m;      # True, was False
```
