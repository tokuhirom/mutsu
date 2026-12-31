# An endless or dying element no longer disturbs sets and type errors

```raku
my @a = (gather { loop { take $++ } }), 1;
my Int $x = @a;                  # X::TypeCheck::Assignment, did not return
```

The message of a type check error and the keys of `set`, `bag` and `mix` read
only a prefix of a `gather` in a list. When an element of a set dies while it is
read, the program's `CATCH` blocks do not run for it any more.
