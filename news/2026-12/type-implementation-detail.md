# `is implementation-detail` works on types

`class A is implementation-detail { }` died with "'A' cannot inherit from
'implementation-detail' because it is unknown", and so did a role, grammar,
module, package and subset. The trait now marks the type, as in Rakudo, and
`A.^is-implementation-detail` reads the mark back (#24264).
