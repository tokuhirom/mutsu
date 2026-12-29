# Faster construction of objects with list defaults or an own `new`

Creating an object whose class gives an array or hash attribute a default (`has @.l = 1, 2`,
`has %.h = a => 1`) no longer takes the slowest way to build an object, and neither do classes
with typed containers (`has Int @.l`). A class's own `method new($a) { self.bless(:$a) }` is
faster too.
