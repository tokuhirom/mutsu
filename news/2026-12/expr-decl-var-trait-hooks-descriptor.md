# A variable trait on a declaration inside an expression hooks its Scalar

The parser runs the user traits of a statement-level declaration against a
celled variable, so a trait that binds a custom Scalar descriptor
(ADR-20492) hooks it. A declaration inside an expression, such as
`f(my $x is traced)`, keeps its traits for the run-time trait op. There the
variable was a plain slot, so the handler's `$v.var` was no container and
`nqp::bindattr` of its `'$!descriptor'` hooked nothing.

The run-time trait op now gives the scalar a container of its own before a
user `trait_mod:<is>` handler runs. Trait::Traced's `t/04-variables.t` tests
30-32 (`sub ($g8r is rw) {...}(my $g8r is traced)`) now trace the store
(#21391).

`.var` answering the variable's cell broke `$v.var.VAR does R` on a scalar
holding a type object: the `does` tried to compose R onto `Any`. The role
mixes into the container, which mutsu keeps on the variable's `.VAR`
reflection, so inside a trait handler that `does` now composes onto the
reflection. This also fixes a parse-time-run declaration such as
`my $dog is doc('barks')`, which failed the same way once its variable
was celled.
