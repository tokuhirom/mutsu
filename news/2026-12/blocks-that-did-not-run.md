# A block that did not run leaves the outer variable alone

A routine with a block that rebinds its own `my $x` read the outer `$x` as
`Nil` when that block did not run: a `once` the second time, an `if` not taken.

```raku
my $x = 1;
my $y = 20;
sub f { once { my $x = 5; $x := $y }; $x }
say f, f;    # 11, was 1Nil
```

- In a sub nested in a routine, such a block bound and incremented the
  routine's variable of the same name.
- The null string of `nqp::null_s` names itself `Str`, `nqp::join` passes it
  over, and an element of a `my str @a` holds it.
