# What a phaser without a block declares belongs to the block around it

`FIRST my $a = 5`, and the same with `NEXT`, `LAST`, `LEAVE`, `KEEP`, `UNDO`,
`POST` and `END`, declares its variable in the block the phaser is written in,
as in Rakudo. The variable is there from the start of the block, unset until the
phaser runs:

```raku
for 1..3 { FIRST my $a = 5; say $a }   # 5, (Any), (Any)
END my $a = 5; say $a;                 # (Any)
```

- `my $a; FIRST { $a = 5 }; say $a` keeps the value the `FIRST` block assigned.
  The declaration reset it.
- `POST` tests the value of its statement: `POST my $a = 0` fails, and so does
  `POST $_ == 5 if False`.
- `my $b = $a; FIRST my $a = 1` is refused where `$a` is an outer variable.
- `FIRST my ($a, $b) := (1, 2)` is refused ("Cannot bind a list of variables in a
  FIRST statement, only in a FIRST block"), and so is one in a `POST`.
