# Env-key name classifiers and infix spelling tables move below the parser's boundary

Part of ADR-21905 (the parser in its own crate). The pure string classifiers of env-key spellings
(`LEX_SELF`, `is_plain_user_lexical`, `lexically_scoped_name`, ...) moved from `env` to a new leaf
module `env_key_names`, and the Unicode infix alias table and hyper-delimiter helpers moved from
`compiled_operator` to `op_names`. Both old modules re-export them, so their callers are unchanged;
the parser, the AST and the RakuAST frontend now name the new homes. `bind_lexical_types_by_bare_name`,
which walks an `Env`, moved the other way, from `term_names` into `env`. The syntax-boundary
baseline falls from 935 to 911 references.
