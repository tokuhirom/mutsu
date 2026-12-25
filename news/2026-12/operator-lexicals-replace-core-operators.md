# A `my &infix:<op>` replaces the core operator, whichever it is

- A `my &infix:<op>` or an `&infix:<op>` parameter now replaces the core
  operator in its scope for every operator Rakudo lets a routine replace. About
  60 of them (`eq`, `==`, `~`, `..`, `but`, `(|)`, `andthen`, ...) used to
  ignore the declaration. The metaoperators over them (`Z+`, `R+`, `>>+>>`,
  `[+]`) call it as well, and so do `map` and `grep` blocks (#23987).
- A program with a `&infix:<=:=>` lexical no longer crashes the compiler.
- `my &infix:<\>>` and other names with an escaped angle bracket parse.
- `..`, `but`, `X`, `Z` and the set operators keep their precedence when a
  `sub` or `multi` redefines them, and `sub infix:<−>` (U+2212) is called.
- A `multi infix:<and>`, `<or>` or `<xor>` no longer replaces the core operator.
