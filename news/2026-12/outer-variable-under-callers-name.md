### A sub's outer variable is its own, whatever its caller names its parameters

A sub that changes a variable of a scope around it could reach a parameter or
a block variable of the same name in the code that called it (#24036):

```raku
sub f { my $x = 'ab'; my sub g { $x ~~ s/a/c/ }; my sub h($x) { callframe; g }; h(5); $x }
say f;    # cb, was ab
```

- `s///`, `tr///`, an `is rw` argument, `:=` and the check for a read-only
  variable now mean the variable the sub was written beside.
- A store to a `my` of a package body does too, and is checked against that
  variable's type.
- `$l++` and `$l += 1` in an `our sub` of a package inside a routine step the
  variable of the block around the sub.
