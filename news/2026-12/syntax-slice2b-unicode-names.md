# The Unicode character-name tables move from `builtins` to `ucd`

Part of ADR-21905 (the parser in its own crate). The tokenizer resolves `\c[...]` names through
the `Name`, name-alias, named-sequence and emoji tables, which lived in `builtins`. They moved,
with their test-only generators, to `ucd` (already below the parser), together with
`char_from_derived_name`; `builtins::unicode_name` is re-exported for its runtime callers. The
regeneration commands write to the new paths. The syntax-boundary baseline falls from 911 to 906.
