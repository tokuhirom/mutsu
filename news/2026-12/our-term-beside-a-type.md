# `our \x` beside a type of its name

`our \x = 1; class x { }; say x` prints 1, as in rakudo. It died with "Cannot
modify an immutable 'x' type object", and beside a package, an enum or a
`my class` the word was the type.
