# A variable trait's descriptor sees the initializer of our and & declarations

A `trait_mod:<is>` handler that binds a custom Scalar descriptor
(`nqp::bindattr($v.var, Scalar, '$!descriptor', ...)`) now sees the
initializer of an `our` declaration, at the top level or in a package body,
and of a unit-level `&` declaration, through the descriptor's `assigned`.
Their traits used to run at the declaration's position, after the
initializer was already stored, because the BEGIN-time lift refused `our`
declarations, `&` names and package-body declarations with an initializer.
A package-body scalar's initializer now stays an assignment at its position,
after the hoisted traits. The handler of an `our` declaration also reads
`$*SCOPE` as `our` (#21870).

Trait::Traced's `module { our $foo is traced = 1 }` test now traces the
assignment. A `&` declaration in a nested block is still not hooked (#21871).
