# Numeric functions of enum values and of strings such as `"0x1F"`

Called as functions, the numeric routines now read an enum value by its number:
`exp(b)` was `NaN`, `round(a)` 0, and `floor(b)`, `abs(b)`, `lsb(b)` and `chr(b)`
ended in "Unknown function". Strings in another notation (`"0x1F"`, `"1/2"`)
work in `acosh`, `cosech`, `atan2`, `log` with a base, `roots` and `=~=`.
`roots` refuses `NaN`, `Inf` and a complex count, and `atan2` a complex argument.

`$object.clone(:name)` ignores a name for which the class has no attribute, so
the copy is `eqv` to the original. `uniprop("Bidi_Mirroring_Glyph")` knows every
mirrored character, and `uniprop("Canonical_Combining_Class")` of an unassigned
code point is `Not_Reordered`.
