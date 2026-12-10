# A readonly `if`/`with` pointy parameter no longer binds to `is rw`

`if 3 -> $t { r($t) }` with `sub r($x is rw)` ran and wrote into `$t`, and through a proto
`{*}` an `is rw` multi candidate matched and wrote the value back. rakudo binds a pointy
parameter of `if`, `with`, `orwith` and `else` readonly, so the call dies with
`X::Parameter::RW` (or `X::Multi::NoMatch` through a proto), exactly as for a readonly
routine parameter (#20922).

The parameter's declaration now carries a `pointy_readonly` mark, and the compiler records it
in the block's scope frame as a scalar with no container of its own (ADR-19693 D2, stage 2a,
the same verdict `my $x := 5` gets). A call argument naming it is compiled as a value with a
`NIL` arg source, so the callee's binder refuses it and no by-name writeback is queued. The
verdict is scoped to the block: an outer same-named variable is still writable after it.
`is rw`, `is raw` and `is copy` parameters are unchanged.

Such an argument no longer reaches the by-name writeback either, which is what the RakuAST
deparser's `orwith $ast.type -> $type { self.deparse($type) }` relied on: those were among
the largest remaining sources in #19693's drain narrowing.

Found on the way: an `is rw` pointy parameter of `if` does not write back to the condition
variable (#20932); `with` does.
