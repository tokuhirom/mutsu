# EVAL's `use lib`, `use` and `need` load before its CHECK-time checks

Rakudo runs a unit's `use lib`, `use` and `need` statements at BEGIN time, so
its CHECK-time checks already know what those modules provide. In an `EVAL`,
mutsu ran them ahead of its checks only in some cases (#13441):

- A `use lib` whose argument was not a literal (`use lib $dir`) was evaluated
  only when the unit ran. The checks could not find a module that only that
  path holds, so `EVAL q[use lib $dir; use M; T.new]` died with
  `Undeclared name: T`.
- After a `use lib`, a plain module was left to run in place, and its names
  were predicted from its source.
- A `need` was left to run in place.

Now a `use lib` whose argument reads only the calling scope is evaluated ahead
of the checks, once. A plain module after a `use lib` and a `need`'d module
are loaded ahead of the checks too. So the checks read the module's real
export stashes, including a name it binds by code, and the registry for a
`need`'d module's qualified names. They no longer predict these from the
source.
