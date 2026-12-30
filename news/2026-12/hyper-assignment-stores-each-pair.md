# A hyper assignment stores each result before it reads the next pair

- `(@b, @b) >>+=>> 1` steps `@b` twice, `@a <<+=>> (1, 2, 3)` steps the elements
  it comes back to again, and `@b >>+=>> @b[0]` adds the new first element to
  the ones after it, as in Rakudo. The later pairs used to work on the values
  from before the assignment.
- After `@a>>.=succ` the elements of `@a` are in new containers: a name bound to
  one of them earlier (`my \e := @a[0]`) no longer writes into the array.
