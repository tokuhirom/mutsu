# `CATCH` and `CONTROL` use their own block's variables

A `CATCH` or `CONTROL` block could read and change a variable of a block below it when that variable had the same name as its own, or lose the change:

```raku
my $r = 0;
{ for 1, 2 { my $r = 1; die "x" }; CATCH { default { $r = 'ERR' } } }
say $r;    # ERR, was 0
```

The same held for `if`, `while`, `given` and bare blocks, for handlers in a `sub` that use a variable from around it, and for the type of the inner variable, which the handler's assignment was checked against (#26097).
