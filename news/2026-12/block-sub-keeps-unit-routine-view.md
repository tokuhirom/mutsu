# A unit-level routine called from a block calls the unit's routines

A block that declared its own `sub h` capturing a variable of the block made
a unit-level routine called from that block call the block's `h` instead of
the unit's (#21848):

```raku
sub h { "top" }
sub f { h() }
{
    my $x = "inner";
    sub h { $x }
    say f();   # top (it printed "inner")
}
```

A `sub` declared in an `if` or `else` branch also stayed callable after the
branch. It is now lexical to the branch.
