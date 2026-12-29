# Faster construction of objects with list defaults or an own `new`

Creating an object whose class gives an array or hash attribute a default (`has @.l = 1, 2`,
`has %.h = a => 1`) no longer takes the slowest way to build an object, and neither do classes
with typed containers (`has Int @.l`). A class's own `method new($a) { self.bless(:$a) }` is
faster too.

A constructor that ends in `callwith(:$a)`, `nextwith(...)` or `self.Mu::new(:$a)` is faster as
well. Such a call now runs the class's own `bless` when it has one, and `$object.Mu::new(:$a)` sets
the attributes it is given.
