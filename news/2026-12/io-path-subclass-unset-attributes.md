# An `IO::Path` subclass's unset attributes read as their type object

`IO::Path.new` on a user subclass (`class PA is IO::Path { has $.w }`) built
the instance with only the path's own attributes, so an attribute the subclass
declares had no slot and its accessor read `Nil` (#20648). The constructor now
starts from the subclass's `CREATE` slots: `$.w` reads `(Any)`, a typed
attribute its type object and an `@` attribute a fresh empty `Array`, as in
rakudo. A declared default is still not applied, since `IO::Path.new` runs no
`BUILDALL` on either implementation.
