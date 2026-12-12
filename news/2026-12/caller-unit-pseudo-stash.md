# `CALLER::UNIT::` reads the caller's compilation unit

`CALLER::UNIT::` is the outermost lexical scope of the compilation unit the
calling code belongs to. Data::Section::Simple uses it to read the data a
script keeps after `=finish`: `get-data-section` looks up
`CALLER::UNIT::<$=finish>`. mutsu had no `CALLER::UNIT::` and answered `Nil`,
so the module died with a type check failure on its `Str` parameter.

The pseudo-package now builds from the caller frame's env chain: the flat
scope it bottoms out at (the program or module scope) plus the unit's
routines, the way `CALLER::LEXICAL::` builds from that frame's whole pad. A
lexical of the calling routine itself is not part of the unit scope and stays
out of reach, as on rakudo.
