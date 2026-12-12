# A `$` parameter bound raw to an Array refuses assignment

`sub r($x is raw) { $x = 7 }; r(@n)` silently did nothing, and
`sub r($x is rw) { ... }; r(@n)` silently boxed the Array. The parameter is
bound to the Array itself, which is no Scalar container, so rakudo dies with
"Cannot assign to an immutable value" for the first and `X::Parameter::RW`
for the second. mutsu now does the same; element stores and method calls
through the parameter (`$x[0] = 9`, `$x.push(2)`) still reach the aggregate
(#20838).
