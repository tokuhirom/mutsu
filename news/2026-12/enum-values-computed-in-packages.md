# The values of an enum are computed when it is compiled, in a package too

`module M { my @n = <a b>; enum E (@n) }` declares an empty enum, as in rakudo: the list has no
elements yet while the module is compiled. mutsu computed the values when the module's body ran.
An enum whose list comes out empty now also gets rakudo's worry, "No values supplied to enum (does
@n need to be declared constant?)", once for each variable of the list.

Three other small differences are gone (#25190):

- `subset S of Int; S.succ` and `subset S of Str; S.uc` warn about `S`, not about its base type.
- `$::E::a` and `$::("E::a")` look for a variable `$a` in `E`. They answered the enum's member.
- A call that can never bind to `R[Int] $x` (a role with type parameters) or `M::C $x` (a type by its
  qualified name) is refused while the unit is compiled, before anything runs.
