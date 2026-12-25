# A dynamic variable of a loop or block ends with it after a `gather` was resumed

In `lazy gather { for 1, 2 { my $*A = $_; take 1; ... }; take $*A // "none" }`
the loop's `$*A` stayed visible after the loop when the `gather` had stopped in
the loop body and gone on later. The same happened for a bare block, for the
other loops, and for a `start` block that waited in the body. Such a variable now
ends with its block or loop, and the enclosing variable of the name shows again.
A dynamic variable of whoever pulls the next element no longer replaces the one
that the loop body declared.

A `for` loop over a lazy list or over `.lines` now has a scope for the variables
its body declares, as a loop over an array has: `for @lazy { my $*A = $_ }` left
`$*A` set, and a block made in the body, `{ my $a = $_; @c.push: { $a } }`,
could end the program with an internal error.
