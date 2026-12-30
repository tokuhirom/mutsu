# A variable bound to a missing element stays bound inside subs

`my $x := %h<k>` where `%h` has no `k` could lose its element when a sub or a
closure used it:

- `given $x`, `for $x` or `with $x` in a sub, called twice, cut the variable off
  from the hash.
- `temp $x` and `let $x` in a closure made the element contain itself when the
  hash or array had an `is default`, and the next read ran out of stack.
- `$x<a>:delete` died with "Can not remove values from a Int" when `%h<k> = 1`
  had made the element in the meantime.
