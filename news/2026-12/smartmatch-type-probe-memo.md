# A smartmatch against a type object memoizes what it asks of the type

Every `$x ~~ T` with a type-object matcher asks two questions of `T`
before the type check itself:

- Is `T` a native type (`int`, `num64`, `str`, or a `native` declaration
  such as `size_t`)? A native type accepts only itself.
- Is `T` a user `subset`? Its `where` clause runs user code, so it takes
  the uncached path.

Each question was a string-keyed registry probe on every match, and the
native probe ran twice per match. Both answers depend only on the type's
name and the registry, so they are now memoized per type symbol. The memo
is invalidated whenever a declaration changes the registry. A subset's
`where` still runs on every match.

This is the check Math::DistanceFunctionish's `args-check` runs on every
distance call of Find-clusters:
`@v ~~ CArray:D || @v.all ~~ Numeric` over a 3-element vector drops from
37,296 to 33,695 instructions (−9.7%), and `@v.all ~~ Numeric` alone from
15,453 to 14,392 (−6.9%), measured with callgrind. Part of #21074.
