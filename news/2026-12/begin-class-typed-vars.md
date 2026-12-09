# A BEGIN reaches a class-typed variable at parse time

A `BEGIN` now runs at parse time when it reaches a scalar typed by a class the
parse composed (ADR-20414, #20166): `my K $x; BEGIN { $x = K.new }` in a
routine or block, where `K` is a purely declarative class of the unit or a
lexical class (`my class K`) of an open scope. The scalar starts from its typed
container holding the class's type object, so `$x.^name` is `K` at BEGIN time
and assigning a value of another type fails the compile, as on rakudo. A
lexical class resolves by its declaration-site key and hides a unit class of
its name; a class the parse did not compose keeps the `BEGIN` in the prologue.
