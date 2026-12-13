# More call-method op name tests become named questions

The VM's call-method ops tested more method names inline: `ASSIGN-KEY` /
`BIND-KEY` choosing a `Hash` for autovivification, `BIND-POS` needing the
call's argument sources, `values | kv | pairs` handing out element
containers, `.raku` on an itemized receiver, the metarole / `NQPMu` render
refusal, the native `Pair.new` alias of its value, and `.new` on an
undeclared type name. Each is now a named question asked once
(`vivifies_as_hash`, `binds_argument_source`, `views_elements`,
`renders_itemized_raku` and `metarole_render_failure` in the new
`src/vm/vm_render_guards.rs`, `constructs_native_pair` and
`undeclared_type_new_error` in receiver classification), ADR-21132 D5. No
behaviour changes.

Part of #11276 and #21132 (D6 condition 2).
