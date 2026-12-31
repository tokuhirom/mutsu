# `FIRST`, `NEXT` and `LAST` run in loops whose block takes several parameters

A `while`, `until` or `repeat` whose block has more than one parameter, a slurpy one, or a
parameter its body writes to was run as a call of that block, and `FIRST`, `NEXT` and `LAST` in
it did not run as phasers of the loop. The parameters are now bound in the loop's own body:

```raku
my $n = 0;
while $n < 3 -> $x, $y? { FIRST print "F"; NEXT print "N"; LAST print "L"; print $x; $n++ }
# FTrueNTrueNTrueNL
```

Also in these loops (#25773):

- an item of a `for` that does not fit the parameter's type no longer leaves the item before it
  in `$_`, or in an outer variable with the parameter's name;
- `LAST` sees what the last iteration bound with `my $x := ...`;
- `given 3 -> $x is copy { $x = Nil; say $x }` says `(Mu)`.

An array that holds a `Slip` or a `Seq` of itself (`@l[0] = @l.Slip`) is printed and compared; it
overflowed the stack before.
