# A report of the RakuAST methods a Rakudo release renames

Rakudo is still renaming the public RakuAST methods before Raku 6.e, and until
now a rename showed up only as a few changed words inside the very long lines of
`rakudo_method_tables.txt`. `scripts/rakuast-method-drift.py` compares two
versions of that table and prints, per `RakuAST::*` class, the methods added,
removed, moved to a parent and probably renamed, leaving out the `IMPL-*` ones,
and says which of them mutsu has a row for (#23484). It also lists the rows for
methods Rakudo does not have; the classes the table omits are looked up in a
running Rakudo.

Between 2026.11 and a build of Rakudo's `main` of 2026-12-21, no method mutsu
has a row for was removed or renamed. The only two rows Rakudo does not know are the documented
extensions `RakuAST::Call::BlockMethod.block` and
`RakuAST::Regex::NamedCapture.hash`. `docs/rakuast/README.md` says to run the
report at every move of the Rakudo baseline.
