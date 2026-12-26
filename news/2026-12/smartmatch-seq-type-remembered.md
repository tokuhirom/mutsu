# `~~` of a Seq against a type is remembered

`@rows.all ~~ (Array:D | List:D | Seq:D)` works out once per type whether a
`Seq` matches, as it already did for a List, an Array or a Hash.
