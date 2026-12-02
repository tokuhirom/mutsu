# A pointy block returning its parameter hands out a read-only Scalar

This is part (3) of #17134. On rakudo, a pointy block whose value is one of
its plain (read-only) scalar parameters hands out that parameter's own
read-only `Scalar`, a fresh one per call. So for `-> $k { $k }`:

- `($a).VAR.^name` is `Scalar`;
- two calls give containers that are not `=:=`;
- assigning through the result dies with "Cannot assign to a readonly
  variable or a value".

mutsu handed out the bare value instead.

Such a tail now compiles to the parameter read followed by
`OpCode::ReadonlyParamCell`. That op wraps the value in a fresh read-only
binding cell (`ReadonlyKind::Alias`). The op only touches the stack, so a
light closure body stays light. A container, or a value that has no item
semantics behind a cell (a list, a `Seq`), passes through unchanged.

`t/routines/signature/pointy-param-returns-readonly-scalar.t` pins these cases
against rakudo. A sub's read-only parameter returned the same way
(`sub s($k) { $k }`) and the `.map` loop's results (#17094) are not covered by
this change.
