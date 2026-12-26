# Stores through element methods reach the container

- `ASSIGN-POS`, `ASSIGN-KEY` and `BIND-KEY` on an `is rw` parameter, a `:=`
  alias, an element or an accessor store into the variable, element or attribute
  behind it, which they create when it is undefined. The write was lost, or
  refused as one to an immutable value.
- `$!x.push(1)` on an undefined attribute was lost.
- Any value that is no list is its own element 0 for `ASSIGN-POS`, an object and
  a hash included, also with several indices.
- `$v[2] = Nil` into an undefined `$v` stores `Any`, not `Nil`.
- `$list[0]:delete` and `%map<a>:delete` answer a Failure.
- `my %s is SetHash = Int` is refused with `X::Assignment::RO`.
- A Set, Bag or Mix assigned to a shaped array is one element of it.
