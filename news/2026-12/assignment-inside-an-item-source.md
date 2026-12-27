# An assignment inside an item's source takes one item

A comma ends the initializer of a scalar, the value of `name => ...` and the
source of `$x += ...`, so an assignment there takes one item, whatever it assigns
to. mutsu took the comma list for everything but a scalar variable:

```raku
my $z = $a.x = 7, 8;               # 7, was (7 8)
my %h = a => %g<k> = 7, b => 2;    # {a => 7, b => 2}, was {a => (7 b => 2)}
$a.x ~= 7, 6;                      # appends 7, was "7 6"
```

An assignment to what a block answers (`f(do { $x } = 5, 6)`) takes the list where
a list is read; such a list was a syntax error.
