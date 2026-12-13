# A Proxy's `\SELF` invocant is the Proxy object, not another FETCH

A `Proxy` whose `FETCH`/`STORE` are methods with a raw invocant
(`FETCH => method (\SELF:) { SELF.current-value }`, as Scalar::History's
`Proxy` subclass writes them) recursed until the stack ran out (#21467). Three
things fetched the Proxy again inside its own FETCH:

- binding the `\SELF` invocant went through the scalar store boundary, which
  FETCHes a Proxy. A sigilless name binds what it is given, so neither the
  invocant nor `my \x = $proxy` FETCHes at the binding any more (a later read
  of `x` does, as on rakudo);
- the slot store then rebuilt the Proxy in its container form, so a method call
  on `SELF` fetched; a sigilless name now keeps the Proxy as handed over;
- FETCH called for a method on the Proxy, STORE, and the re-FETCH after an
  lvalue assignment passed the container form as the invocant; all of them now
  pass the decontainerized Proxy object, as the value-context FETCH already did.

Scalar::History's test suite now prints exactly what rakudo prints.
