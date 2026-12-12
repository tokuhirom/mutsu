# `$obj(args) = value` assigns through an `is rw` `CALL-ME`

Raku calls an object through its `CALL-ME` method, so `$obj('k') = $v` assigns
into whatever an `is rw` `CALL-ME` hands back: an attribute's container, a hash
element, or a `Proxy`. Hash::MultiValue relies on it for `%t('b') = 8, 9`.
mutsu died with "Cannot modify an immutable value (cannot assign through
non-callable value)".

`callable(args) = value` with call arguments now compiles to its own opcode,
`AssignCallOnValue`. The VM calls an object the way a plain `$obj(...)` call
does, which already returns the `is rw` container untouched, and writes the
value through it; a `CALL-ME` that is not `is rw` refuses with
`X::Assignment::RO`. Routine and method objects keep the routine-lvalue rules
they had. The write used to be a runtime builtin call, and teaching that
builtin about `CALL-ME` would have been one more slow path.

The zero-argument spelling (`$obj() = v`) is still lowered like an expression
value and does not reach `CALL-ME` yet (#21349).
