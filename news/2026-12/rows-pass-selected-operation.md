# Buf, Promise, arity/count and precedence rows pass their selected operation

The built-in method rows for `Buf`'s mutators, `Promise`'s `then`/`andthen`/
`orelse`, `Code` and `Signature`'s `arity`/`count`, and `Code`'s
`prec`/`precedence`/`associative`/`is-implementation-detail` now hand the
shared implementation an enum naming the operation instead of the method's
name, so no helper on the way matches the name a second time (ADR-11276
§9.218). Behaviour is unchanged; a new test pins each method through a literal
and a dynamic name.
