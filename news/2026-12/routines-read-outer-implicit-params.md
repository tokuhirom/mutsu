# A routine reads the `@_` and `%_` of the code around it

A sub declared where `@_` or `%_` is already a variable reads that one, as in Rakudo: `sub f(*@_) { sub g { @_.elems }; g }; f(1, 2)` is `2`, and `g` takes no arguments. A block or an anonymous sub in a method (`method m { (1, 2).map({ @_.elems }) }`) has its own `@_` instead of failing ([#23158](https://github.com/tokuhirom/mutsu/issues/23158)).
