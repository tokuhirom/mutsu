# A `start` in a routine no longer overwrites the file's variable

Calling `sub r(@n) { await start { ... } }` stored the argument into the `@n`
of the file, if it has one:

```raku
sub r(@n) { await start { 1 } }
my @n = 1, 2;
r([3]);
say @n;    # said [3]
```

A `start` publishes the variables of its routine to the new thread by name, and
took the file's variable for the routine's own. It now writes only the
variables of the routine (#25896).
