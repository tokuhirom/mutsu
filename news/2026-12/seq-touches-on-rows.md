# A Seq method's lazy strategy is registered with its row

What a method does to an unreified `Seq` before its row runs used to be a
chain of `method == "…"` tests in the VM's consumption guard
(`reify_or_consume_seq_target_inner`): `Bool` pulling one element, `elems`
asking an iterator for `count-only`, `map`/`grep`/`first`/`lazy` streaming a
gather, `iterator` handing out the Seq's own iterator, `raku` rendering a
consumed Seq, and so on. Each is now a *touch* in
`src/builtins/method_table/seq_touch.rs`, registered by the owner a `Seq`
resolves the method to, and the guard asks the table in two phases around its
generic checks. A unit test fails when a touch sits on an owner a `Seq` never
reaches. This is ADR-21132 slice 3 (part of #11276); behaviour is unchanged.
