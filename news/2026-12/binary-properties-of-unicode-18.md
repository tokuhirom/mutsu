# The binary Unicode properties are of Unicode 18 too

`uniprop` read the General_Category of a character from the Unicode 18 table, but
`Alphabetic`, `Lowercase`, `ID_Start` and the other binary properties from the
older tables of the `regex-syntax` crate. A character that crate did not know had
no property at all: `0x05C8.uniprop("Alphabetic")` was `False`, and `/<:Mn>/` did
not match it. All of them now come from tables generated from the same Unicode
version (`scripts/gen-unicode-tables.py`) or are derived from those by the rules of
UAX #44, and mutsu no longer links `regex-syntax`.

Also fixed on the way:

- `Word_Break` and `Sentence_Break` follow the Unicode data exactly;
- `.fc` folds the capitals added since Unicode 14 (`"\x[A7CB]".fc`);
- `.tc` and `.tclc` leave a Georgian letter as it is;
- a noncharacter is assigned: `/<:C>/` and `/<:Any>/` match it, and an unassigned
  codepoint has no property.
