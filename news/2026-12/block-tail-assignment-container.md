# The last statement of a block answers its container

A block whose last statement is an assignment, a `try` or an `if` now hands
out the variable, the element or the attribute itself where one is wanted:

```raku
my $y := do { $z = 4 };        $y = 9;     # $z is 9
my $w := try { $o.a = 4 };     $w = 9;     # $o.a is 9
my &f = { if $c { $z = 4 } };  f() = 7;    # $z is 7
sub g(\x) { x = 3 };  g(do { $z });        # $z is 3
(do { $z }) = 9;  (try { $z }) += 1;       # were refused or did not compile
```

`undefine do { $z }` clears `$z` (#23989).
