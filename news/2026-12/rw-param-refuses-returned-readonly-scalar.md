# An `is rw` parameter refuses a routine's returned read-only Scalar

Since #17094, a routine's plain parameter returned bare is its own read-only
Scalar. mutsu's `is rw` checks took any container for a writable lvalue,
including that one. As a result, `sub rw($a is rw) {...}; rw(s(1))` bound
instead of dying with `X::Parameter::RW`. Multi dispatch also chose an
`is rw` candidate for such an argument over its read-only sibling, so
`PDF::COS::Coercer`'s `coerce-to($obj is rw, ...)` assigned to the read-only
Scalar. `PDF`'s `t/cos-tie-entry.t` died with "Cannot assign to a readonly
variable or a value".

A read-only cell is now no writable container in each of these checks:

- multi dispatch's rw candidate check;
- the general binder's positional and named rw arms, including a variable
  bound to the cell (`my $v := s(1)`);
- the light call path's rw admission and promotion.

`is raw` still binds the cell as it is (#20137, #20143).
