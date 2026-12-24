# Unicode property names, and fractions as numbers

`uniprop`, `uniprops` and `unimatch` know rakudo's short names in rakudo's
spelling (`age`, `WSpace`, `EPres`), take the value of a property as a name of
it (`0x3042.uniprop('Lu')` is `Lo`), and answer `0` for a name they do not
know. A name that is both a script and a block matches as the script. Case
mappings come back normalized (#23512).

A vulgar fraction is a number in more places: `<½>` and `"½"` are `0.5`, and
`0xF½`, `0xF²` and `0b1½` are literals. `↉` has the value 0, and 13 characters
(`京`, `秭`, cuneiform numbers and others) got their missing values.

A word operator or statement modifier glued to a number (`1x 4`, `1if 1`) is
refused as in rakudo; it used to be read as if a space stood between them.
