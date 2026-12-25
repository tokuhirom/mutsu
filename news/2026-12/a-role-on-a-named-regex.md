# A role mixed into a named regex stays, and the regex still matches

`&r does Role` (and `G.^lookup("t") does Role`) was lost at the next reference,
because each `&r` built a new value. The role now belongs to the declaration,
as it does for a `sub`.

A regex with roles (`/a/ but Role` too) matches as the regex it is: `~~` gives
the Match, and `.match`, `.subst`, `.split`, `.comb`, `.contains`, `.trans`,
`s///` and interpolation into another regex work with it. `.contains`, `.trans`
and interpolation also accept a plain named regex (`"ba".contains(&r)`) (#24029).

`.AST` of a named regex shows its `is` traits, and an EVAL of the tree runs them
(#23411).
