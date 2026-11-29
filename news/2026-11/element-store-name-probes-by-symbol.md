# An element store stops re-reading its target's name

`@a[$i] = $v` runs `exec_index_assign_store`, which asked three questions about
the target's name on every execution, all from its text:

- whether it is an attribute (`@!a`, `@.a`, `%!h`, `$!h<k>`), once before the
  store and once after it, by parsing the twigil;
- for the shared-side store of a celled array (ADR-18752), which local slot holds
  it, by looking the text up in the interner;
- and, for a captured `@a` that is not a local of the `start` block, its env
  binding, by interning the text again.

The attribute test is now memoized per symbol (`value::is_attr_twigil_sym`, one
atomic load), and the shared-side store resolves the slot and the env binding
through the constant's pre-interned symbol. That saves about 490 of the roughly
1,700 instructions of a store into `bench-threads`' shared `@slots` (#19406):
its write half went from 141.0M to 127.2M instructions. `t/oo/attribute/attr-element-store-name-gate.t` pins every attribute
form, a same-named lexical, a package array and four threads storing into one
captured array.
