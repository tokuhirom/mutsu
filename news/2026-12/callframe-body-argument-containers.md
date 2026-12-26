# Routines that use `callframe` see their arguments' containers

A routine whose body uses `callframe` runs on mutsu's general call frame. Three
results differed there from an ordinary call, and now agree with Rakudo:

- After a write to an `is rw` or `is raw` parameter, a raw slurpy or a capture
  element, the body read the old value from the variable it had been passed when
  it closed over that variable, and `=:=` said that the two were different.
- The default of a renamed named parameter (`:o(:$own) = $own`) saw an outer
  variable with the name of the parameter. A parameter renamed twice did this
  in every routine.
- An element store into a type object held by a read-only `Any` parameter was
  reported as `X::Assignment::RO`.

The last message is also right now for parameters of type `Cool`, `Array`,
`Hash` and other classes that do `Iterable`, in every routine: "Cannot assign
to a readonly variable or a value".
