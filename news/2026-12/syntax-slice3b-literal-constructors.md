# Literals are built without naming `Value`

Part of ADR-21905 (the parser in its own crate). `ast::Literal` gains named constructors
(`Literal::str`, `str_from`, `int`, `bigint`, `num`, `truth` and the `NIL`, `TRUE`, `FALSE`,
`WHATEVER` constants), and the parser's `literal_str` helper now returns a `Literal`. About 500
places that wrote `Literal::from(Value::str(..))` and the like now use them, so 28 parser and
AST files no longer import `crate::value::Value` at all: the syntax-boundary ratchet drops from
908 to 863 references (415 to 387 files). The values built are the same as before.
