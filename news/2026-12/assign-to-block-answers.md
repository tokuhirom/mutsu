# Assignments to what a block answers

An assignment to what a block answers works inside a larger statement too:

```raku
my ($x, $y) = 1, 2;
my $z = do { $x } = 5;    # was "Strange text after block"
say do { $x } = 6;
```

Where the block answers no container, the assignment is refused when it runs,
as in Rakudo: `{ 1 } = 3`, `gather { … } = 3`, `eager { 1 } = 3`,
`start { … } = 3`, `BEGIN { 1 } = 3`. Some of these were syntax errors and some
ended in an internal error. `self = 3` names the object, and `say self = 3` no
longer passes in silence.

Refused at compile time now:

- a comma where the first argument of a core routine should be (`abs , 3`);
- an `=` glued to a routine that wants arguments (`say=3`);
- `self = 3` outside of a method.
