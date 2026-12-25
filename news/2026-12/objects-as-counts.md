# Built-ins ask an object for its count

`"abc".substr($obj)`, `.chop`, `.indent`, `.skip`, `.combinations`, `.AT-POS`,
`.head`, `.tail`, `.rotor` and `.roll` ask an object given as the count or the
position with its own `.Int`, `.Real` or `.Numeric`, as Rakudo does. `substr`
and `skip` ignored the object and the others died with "No such method".
