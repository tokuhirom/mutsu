# A slang's `sigilless-variable` token runs as written

Slang::Nogil and Slang::Emoji let `my NAME = 42` declare a variable with no
sigil by overriding the `sigilless-variable` token. mutsu used to read the
token's source, set a parser flag when it saw `<.ident>` or `:So>`, and keep a
Rust copy of Nogil's keyword list. Now the parser asks the slang host to match
the slang's own token where a declaration's name stands, with `$*IN-DECL` set
to `variable` as in rakudo, and takes the name the token matched. A slang
whose token accepts other names, or refuses names of its own, works the same
way. Two of ADR-15762's mode flags are retired.
