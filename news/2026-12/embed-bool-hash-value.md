# A Bool held in a Hash reaches an embedding host as a Bool

Through `mutsu::embed`, a routine that returned `%( a => True )` handed the host
`RakuValue::Other { type_name: "Bool", raku: "Bool::True" }` for the entry, where
a Bool in an Array, in a List or returned on its own arrived as
`RakuValue::Bool`. A host that read a script's state as plain data had to accept
both forms.

A Hash holds a Bool in an item container, and the conversion that turns a
result into a `RakuValue` read through a container cell but not through an
item container, so the value fell to the arm for types the host has no form
for. The conversion now reads through an item container wherever it meets one:
`%( a => True )`, a Hash filled by assignment, a nested Hash, and `$[1, 2]` or
`$%( … )` as an element or as the whole result all arrive as the value held.

`tests/embed_api.rs` pins each of these forms
(`an_itemized_value_arrives_as_what_it_holds`).
