# A parenthesized list is one parametric role argument

`R[(1, 2)]` and `R[$list]` pass ONE type argument, a `List`, to a parametric role, the way
`f((1, 2))` and `f($list)` pass one argument to a call; `R[1, 2]` passes two. mutsu compiled
the parenthesized list to the same two-element list as `R[1, 2]`, and read a scalar variable's
list the same way, so `$obj does R[("x", 5)]`, `C.new but R[("x", 5)]` and a trait handler's
`$r does R[$probe]` found no candidate of a one-parameter role or bound the wrong value (#19881).

The compiler cannot tell a role from a sigilless list, a constant or a sub call that is
subscripted the same way, and those still slice (`t[(0, 1)]` is `t[0, 1]`). So it emits a new
`WrapGroupedRoleArg` op between a bareword target and a parenthesized-list or scalar-variable
subscript. At run time the op wraps the index as one argument only when the target is a role
type object. A Slip still spreads, as in `R[|@a]`.

`t/oo/role/parametric-role-grouped-list-arg.t` covers `does`, `but`, a sigilless binding, a
routine invocant, a trait handler, the slicing forms, and `R[a, b]` still being two arguments.
