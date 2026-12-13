# `submethod BUILD(:@!attr)` keeps the attribute's element type

`has Str:D @.trans; submethod BUILD(:@!trans) { }` binds the constructor's
`trans` argument straight into the attribute. That binding is an assignment
into the attribute's typed `Array[Str:D]`. mutsu stored a plain `Array`
instead. The accessor still reported `Array[Str:D]`, but `@!trans` read inside
the class was untyped, so passing it to a `Str:D @values` parameter died with
"You have to pass an explicitly typed array" (Build::Graph, #21844).

An attributive `@` or `%` parameter now gives the value it binds the element
type the attribute declares, in both the fast named-parameter binder and the
general one. An untyped attribute still gets a plain `Array` or `Hash`.
