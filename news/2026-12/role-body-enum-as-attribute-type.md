# A `my enum` of a role body works as an attribute type again

`role R { my enum E <Aa Bb>; has E $.T }` could not be composed into a class
that is instantiated: `C.new` died with `expected E but got E (E)`. The class
now checks the attribute against the role's own enum. This was a regression
since v2.0.0 ([#24480](https://github.com/tokuhirom/mutsu/issues/24480)).
