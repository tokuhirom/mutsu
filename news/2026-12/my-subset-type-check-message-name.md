# A `my subset` is named by its source spelling in type-check messages

A lexically declared subset or type is stored under a name that carries its
declaration-site id. Only the scalar-assignment message stripped it, so
parameter-binding, element, `:=` binding and return-value failures read
`expected U\01 but got Int (5)` where rakudo says `expected U`. Every
type-check message builder now names the expected type through one helper,
`expected_type_display`, which also keeps the declared name of a
package-scoped enum (#20990).
