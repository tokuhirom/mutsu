# Slices keep the elements' containers in more places

A slice of an Array is the List of its elements' containers, so what holds one
sees a later store into the Array. That was true of `my $r = @a[0, 1]` only.
Now it also holds for

- an index that is a sequence, a Seq, `|$i`, `*-2 .. *` or the list a method
  answers, and for `@a[*;0]`
- a list among the indices: `@a[(0, 1), 2][0][0] = 9`,
  `for @a[(0, 1), (2,)] { .[0]++ }`, `$_++ for flat @a[(0, 1), 2]`
- a slice stored as one item: `@c.push(@a[0, 1])`, `%h<k> = @a[0, 1]`,
  `[@a[0, 1], 4]`, `{ k => @a[0, 1] }`, `$(@a[0, 1])`

`.roll` gives the containers too.
