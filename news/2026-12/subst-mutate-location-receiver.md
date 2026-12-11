# `subst-mutate` writes through an `is rw` accessor and a subscript element

`Str.subst-mutate` binds its invocant `is rw`. mutsu handed the row only a
named variable to write back to, so `$obj.attr.subst-mutate(...)` on an
`is rw` attribute, `%h<k>.subst-mutate(...)` and `@a[0].subst-mutate(...)`
all died with "the following candidates match the type but require mutable
arguments".

The compiler now asks for the receiver's *location* when the method replaces
its receiver's value (`method_table::writes_receiver_value`), reusing the
producers ADR-13823 introduced for vivifying methods: a zero-argument accessor
read yields the attribute's container, and a subscript yields the element's
cell. The `Str` and `Cool` rows store the new value through that location, so
a typed attribute still refuses a `Str` with `X::TypeCheck::Assignment`, and a
read-only accessor or a literal still binds no candidate, as in rakudo
(#20974).
