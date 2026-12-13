# Future: role-name return types, `.bless` on role-carrying objects, and imported core-routine multis

Three fixes found with the Future distribution, which now matches rakudo on
every test file.

- Inside a role with a defaulted type parameter (`role Fu[::T = Any]`), the
  role's own name in a return type resolved to its pun class. An object made
  from the role type object (`Fu.bless`, `Fu!private`) failed `--> Fu:D` with
  "expected Fu but got Any". It is now checked against the role itself.
- `.bless` on an object that carries roles (an instance of such a role, or a
  `$obj but R` mixin) died with "bless can only be called on a class or
  instance". It now blesses the base class and composes the same roles, as
  on a mixin type object.
- A module's proto-less `multi await(Future $f) is export` adds a candidate
  to CORE's `await`, but an imported family with a core routine's name took
  only the module's candidates, so `await $promise` died with
  X::Multi::NoMatch. A call none of the candidates accepts now reaches the
  core routine, in the importer and inside the module.
