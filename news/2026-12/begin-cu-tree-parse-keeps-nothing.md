# The `$*CU` tree's re-parse runs no `BEGIN`

The tree a program's `$*CU` answers after its parse can be rebuilt from the
unit's source (`slang_replay::replayed_compunit`). That parse went through
the parse-time `BEGIN` path again: with no loader reachable it kept each
`BEGIN`, and `MUTSU_TRACE=begin` reported every `BEGIN` of the unit as kept in
the BEGIN-time prologue, with no file name, although the program's own parse
had already run it. Seven `t/rakuast/` files and a compunit test that read
`$*CU` counted against ADR-20166's close condition for that reason only.

The tree-only parse now leaves each `BEGIN` as written and reports nothing; the
unit's own parse decides and reports (#20166).
