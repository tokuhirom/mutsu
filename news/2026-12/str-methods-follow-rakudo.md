# `Str` methods: line breaks, counts, positions, case and malformed numbers

A run of RakuLaws found these differences from Rakudo (#23511):

- `.lines` and `.chomp`, on strings and `.lines` on a `Supply`, know every
  Unicode line break (NEL, LINE SEPARATOR, VT, ...), `.indent` indents the lines
  they end, and `.chop` drops `"\r\n"` as one character.
- `.chop` and `.indent` coerce their count (`"a".indent(2.7)`, `.chop("1.5")`) and
  refuse one that is no number. `.indent` continues tabs with tabs.
- `.contains`, `.substr-eq` and `.indices` coerce their position. One past the
  end finds nothing; any other bad one is an `X::OutOfRange` `Failure` that names
  the method and the position.
- `"\x[1F80]".uc` is `ἈΙ`, `"\x[587]".tc` has one capital, and `.wordcase` starts a
  word at a letter, not at `_`.
- `.Int` refuses `"0b1_"`, `"1__2"` and the like, as `.Numeric` did, and the
  error of a string that is no number says where it stops being one and why.
- `.encode` dies for an encoding it does not know instead of answering UTF-8.
- `utf8-c8` keeps the bytes of text that is not in NFC through a concatenation.
- `"".split(/x*/)` is `("", "")`; `"abc".comb({ ... })` is an `X::Multi::NoMatch`;
  `"abc".substr` is the whole string; `Uni.raku` is in lower case.
- A variable bound to `.substr-rw(1, 4)` reads those four characters of the
  string after a store, whatever the length of the text that was stored.
- A mark does not compose with a byte that `utf8-c8` marked as not valid.
- `(111, $a).chrs` reads a variable among the elements, and a mark given to `chrs`
  composes.
- `/$q/` and `/"$q"/` with `q` in the variable do not match the base of a marked `q`.
- `Encoding::Registry.find` answers the same object for every name of an encoding.
- `$uni[*-2 .. *]` and `$uni[*-2, *-1]` count from the end.
- `chrs(101, 769)` and `~$uni` are in NFC, as every other string.
- `uniprop` and regexes know `Indic_Conjunct_Break` (`InCB`) and `ExtPict`, and
  `Extended_Pictographic` follows the current Unicode.
- `"\x[1F80]b".tclc` keeps the titlecase letter `ᾈ`.
- `0b1_` and `0x1__2` are syntax errors, and `<0b1_>` is a `Str`.
