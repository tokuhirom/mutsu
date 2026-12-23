# Instances of Array and Hash subclasses flatten like an Array or a Hash

An instance of a class that `is Array`, `is List` or `is Hash` is now a list
wherever a plain Array or Hash is one: `*@x` and `+@x` parameters, `append` and
`prepend`, `flat` and `flatmap`, `sort`, `join`, `set`, `max` and the other list
routines, and `%h = %sub, k => 1`. One that a `$` variable, an array element or
a hash value holds stays a single item, and its `.raku` shows the `$`. A plain
Hash given alone to a `+@x` parameter is taken apart into its pairs as well
([#23220](https://github.com/tokuhirom/mutsu/issues/23220)).
