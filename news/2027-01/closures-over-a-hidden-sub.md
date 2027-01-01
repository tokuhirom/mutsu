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

A routine in a block that has already ended is no longer taken for the outer
one either, also where the outer one is a `multi`, an `our sub` or an exported
sub:

```raku
multi q() { "outer" }
{ if 1 { sub q { "inner" }; q() }; my $c = { q() }; say $c() }   # outer; was inner
```

In the body of a closure, `&q` in an inner block that declares its own `q` is
that one, also where the closure reads the outer `q` elsewhere.
The same for a call `&q(1)`, for a closure written before the block's `sub q`,
and for a sub of the inner block when the block around it runs an `EVAL`.
