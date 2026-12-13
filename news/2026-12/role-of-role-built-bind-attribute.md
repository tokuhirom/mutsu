# `is built(:bind)` survives a role composed through another role

`role T { has Mu $.r is built(:bind) is rw }; role E does T { }` dropped the
trait when `E` took over `T`'s attribute, so `E.new(r => @a)` and a class
doing `E` stored a copy of `@a` in a Scalar (`.raku` gave `$[1, 2]`) instead
of binding the argument. The trait now goes with the attribute. A
`Trait::Traced` trace result is rendered from such an attribute (#21689).
