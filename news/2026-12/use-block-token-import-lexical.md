# A token imported by a `use` in a block stays in that block

`{ use M; ... }` imports `M`'s exported subs for the block only, but an
exported `token`/`regex` outlived the block: the import writes it into the
package-wide token table, and nothing removed it when the block's import scope
ended. The token import is now logged like the other registry writes an import
makes (`ImportWrite::TokenDefs`), so the scope's pop restores what it replaced
and `<DIGS>` no longer resolves after the block, as in rakudo (#21409).
