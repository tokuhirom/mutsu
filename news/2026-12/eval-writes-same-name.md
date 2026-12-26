# A write inside an `EVAL` or a regex no longer reaches a caller's variable of the same name

Inside an `EVAL`, a regex code block that ran more than once could give its
variable to every calling frame that had one of the same name:

```raku
EVAL q[
    my $x = 'outer';
    my $r = (sub { my $x = 0; "abab" ~~ m:g/ a { $x++ } b /; $x })();
    say "$x $r";
]
```

This stopped with an internal error, and a nested `EVAL` that assigned to
such a variable changed the caller's. The code now writes only the variable
its scope declares, and prints `outer 2`.
