# `$=pod` is made from the unit's RakuDoc blocks

`$=pod` came from line scanners of its own, which knew only part of RakuDoc.
It is now made as in Rakudo: the blocks are read into `RakuAST::Doc::Block`
nodes, the same ones `.AST` gives, and those become the `Pod::*` objects.

What changes in a program:

- `=begin input` and `=begin output` read formatting codes, `:allow` chooses
  the codes of a block, and `E<65;66>`, `E<LATIN CAPITAL LETTER D>`,
  `D<a|b;c>`, `X<a|b,c;d>` and `« »` have the contents and `.meta` they should.
- Configuration works on every kind of block and goes on over lines that start
  with `=`.
- Tables divided by `+`, with several rows of headers or an empty last cell
  have the right rows.
- A block that is not closed, or closed by another name, a formatting code
  without its end, a table without data and a table that mixes `|` with
  spaces are errors when the program is compiled.
- A configuration value may be any constant expression (`:a(1 + 2)`,
  `:b(q[x])`). As in Rakudo, a value that is not constant, or `:key<>`, leaves
  the block without a configuration.
- `--doc` and `--doc=NAME` load `Pod::To::Text` or `Pod::To::NAME` and render
  `$=pod` with it. They used a scanner of their own that knew headings and
  items; tables, code blocks and formatting codes were missing.
- `$=finish` in an `EVAL` keeps its last line ends.
