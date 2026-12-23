# An element store through a typed `$` variable checks the variable's type

`my Int $s; $s[0] = 1` makes a new `Array` and assigns it to `$s`, which an
`Int` variable refuses. mutsu took the declared type for the type of the
elements instead, so this store was accepted and `my Str $s; $s<a> = 1` failed
with a message about an element. The container is now assigned to the variable
first, through its ordinary assignment, for every form of the store: slices,
`++`, compound and nested subscripts, `.push` on an element, `$!x[0] = 1`, and
`$obj.x[0] = 1`. As on Rakudo:

- `my Array[Int] $s; $s[0] = 1` makes an `Array[Int]`, and a `Hash[Int]`
  variable a `Hash[Int]`.
- A role, `Iterable`, and `Set` refuse the store with `X::Assignment::RO`.
- A read-only parameter holding a type object is no longer written to.
