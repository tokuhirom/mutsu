# A closure calls the sub that is visible where it is written

A closure, a class method or a sub of a block that was called from a block with
a sub of the same name called the block's one (#26024):

```raku
sub q { "outer" }
my $c = { q() };
{ my sub q { "inner" }; say $c() }   # outer; was inner
```

The default of an attribute likewise calls the sub its class declares, not one
of the same name in the block around the class.
So does the default of a parameter, when the sub is called from a block that
runs an `EVAL` and has a sub of the same name.
