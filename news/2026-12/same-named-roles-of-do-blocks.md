# Roles of one name in two `do` blocks are two roles

`do { my role T[::A] { … }; T[Int].new }` and a second `do` block with a role
of the same name shared one role group, so the pun of the first answered for
the second. A `my role` now joins an earlier one only while that one is still
bound to the name (#23723).

A role that hands its own type parameter to the role it does
(`role Outer[::Kind] does Inner[Kind]`) no longer looks the name up when it is
declared. It died when an earlier block had declared a type `Kind` (#23724).
