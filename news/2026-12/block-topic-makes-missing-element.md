# `{ $_ = 5 }($x)` makes the element `$x` is bound to at once

For `my $x := @d[3]` the element appeared only after the block had returned, so
the block did not see it, and an assignment to `@d` inside was undone. The same
held for `@d[3] orelse { $_ = 5 }`. `$_ = Nil` stores the `is default` value.
