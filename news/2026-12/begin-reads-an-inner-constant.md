# `BEGIN` reads the constant of its own scope

A `BEGIN`, `INIT` or `CHECK` in a routine, block, class or role now reads a
constant declared there. It read an outer one of the same name, or no value.

```raku
constant $e = "outer";
sub f { my constant $e = "inner"; my $x = BEGIN $e; $x }
say f;    # inner (was: outer)
```

The value of an inner `constant` is also computed once, before the program
runs, so a `BEGIN` and the code around it see the same object. A constant named
like a core term, such as `constant e = 5`, is found by a `BEGIN` too.
