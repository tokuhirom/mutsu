# The regex AST names its types where they live

Part of ADR-21905 (the parser in its own crate). `regex_tree` spelled the regex token types
through `crate::runtime`'s re-exports (`crate::runtime::RegexAtom`, ...) although they are defined
in `regex_syntax`, below the parser; it now names `crate::regex_syntax::types` directly, and
`regex_syntax` joins the modules that move to the syntax crate. The syntax-boundary baseline falls
from 906 to 842 references (the 73 `runtime` paths in `regex_tree` are gone; `regex_syntax`'s own
few references to `value` and `runtime` are now counted).
