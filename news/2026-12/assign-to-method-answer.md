# Assigning to what a method of an array answers

`@a.splice(1, 2) = 5` died and `@a.push(3) = 5` pushed 5 in place of 3. The
method now runs with its own arguments, and the assignment goes to the array
it answers: `@a` itself after `.push`, the removed elements after `.splice`.

- An `is rw` method that `augment` adds to `Array` or `Hash`, or that a role
  mixed into an array brings, takes an assignment (`@a.start = 8`).
- An element of an array or hash with roles mixed in can be bound with `:=` and
  passed to an `is rw` or raw parameter.
- `my @r = do for @a.values { @a.push(...); ... }` goes on with the elements its
  body adds.
- `temp $x` of a read-only parameter is refused.
