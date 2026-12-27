# uniprop reads Bidi_Class, Joining_Type, Joining_Group, Vertical_Orientation and Decomposition_Type from the Unicode data

These properties were written by hand for the older scripts, so thousands of characters
answered a default: `"\x[1F600]".uniprop('bc')` is `ON` now. `uniprop('vo')`
(Vertical_Orientation) is new; it answered 0. The tables are generated from Unicode 18 by
`scripts/gen-unicode-tables.py`, and every codepoint answers as in Rakudo.

#25048
