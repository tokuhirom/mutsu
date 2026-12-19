# `nqp::create` and `nqp::getattr` results stored in loops run in loop kernels

ADR-9291 K7 adds two producers to the value lanes of K6: `$t = nqp::create(C)`
for a class whose `nqp::create` makes a plain instance (checked at kernel
entry: no `DESTROY`, no special storage, not uninstantiable), and
`$t = nqp::getattr($r, C, '$!a')` on a local receiver the loop names nowhere
else. Both now run inside the loop kernel instead of taking the whole loop
back to the interpreter.

The `getattr` producer reads its receiver in place when a `GetLocal` would
push a plain clone (a scalar, or a plain `@` / `%` local through the new
`get_local_plain_aggregate`), and `nqp_attr_value` no longer clones its
receiver to look for a RakuAST field. `nqp::create` of a `Create`-kind type
object goes straight to `create_plain_instance`, and the per-class create
shape now keeps the list of its `@` / `%` attributes instead of rebuilding it
on every create.

§1.2 rows (release, ns per iteration, rakudo in brackets): `getattr` of an
Array's storage 146 -> 42 (10.3), `create` 186 -> 135 (16.9). Both rows stay
above the stage's 2x gate; the remaining cost is the producers' own work
(instance allocation and the previous instance's drop for `create`, the
attribute read and the storage view for `getattr`), reported in the PR as the
ADR's stop rule asks.
