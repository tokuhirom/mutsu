# Readonly infix operands skip `is rw` multi candidates

A user-defined infix multi with an `is rw` candidate and an `is readonly`
sibling, like Red's `infix:<eq>(Red::AST $a, Str() $b is rw)` /
`(…, Str() $b is readonly)` pair, picked the `is rw` candidate for a readonly
renamed named parameter (`:from($lang)` used as `$x eq $lang`) and the binder
then died with "Parameter '$b' expects a writable container". An infix operand
reaches multi dispatch as a VarRef with no pending call-site source, and the
dispatch gate consulted only the latter. It now derives the source name the
way the binder does, the VarRef's own name first, so the readonly sibling is
chosen as in rakudo. Red's `t/047-rypervenche.rakutest` passes again (#19724).
