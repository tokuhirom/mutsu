# A routine in a `do` block calls its own sibling

`my $d = do { my $x = "inner"; my sub h { $x }; my sub r2 { h() }; &r2 }`
returned a code object whose `h()` called the program-scope `sub h` once the
block was gone, printing `top` where rakudo prints `inner`. A value-position
block did not mark the routines declared in it as block-scoped, so they were
treated as program-scope siblings that a by-name call reaches without a
binding. They are now marked as declared in a block (#22076).
