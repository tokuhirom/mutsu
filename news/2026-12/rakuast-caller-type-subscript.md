`Str.AST` now rejects `K[0]` with `X::NotParametric` when the caller
declares a plain class `K`. A dotted index `K.[0]` still reads an element.
Asking a RakuAST declaration type for its scope or `.is-lexical` now
reports that the call needs an instance (#24929).
