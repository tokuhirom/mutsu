# A parse-time BEGIN sees a scalar's `is default`

A scalar declared with `is default(...)` of a literal (`my $x is default(3)`,
`my Int $n is default(0)`) now has its static container in the unit pad, or in
its scope's table when it is nested: a parse-time `BEGIN` reads the default,
`Nil` restores it and a type still checks what the `BEGIN` assigns.

Before, the trait counted as a BEGIN-time prologue effect, which held every
later `BEGIN` of the unit in the prologue (ADR-20414, #20166), and a nested
`BEGIN` read the run-time initializer's value instead of the default:

```raku
my $r;
{ my $d is default(3) = 5; BEGIN $r = $d }
say $r;   # 3, as on rakudo (was 5)
```
