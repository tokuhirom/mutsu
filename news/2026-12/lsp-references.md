# The language server answers `textDocument/references`

`mutsu-lsp` now finds the references to the name under the caret in the open
document. A variable's uses are those whose resolved declaration is the same
node, so a shadowing `my $x` in an inner scope and a `$x` in a comment are not
counted, while one interpolated in a string is. A routine's calls and `sub`
declarations are matched by name.

The occurrences come from the RakuAST tree the parser crate builds: every node
carries its exact source range (or none, never a guess), which settles the
backtracking hazard #7547 worried about. `mutsu_syntax::parse` gained a
`resolve_lookups` option, and `RakuAstNode` gained `resolution()` and
`source_range()`.
