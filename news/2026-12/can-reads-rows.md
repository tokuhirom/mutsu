# `.^can` no longer reports ClassHOW's meta-methods

`.^can` fell back to the class's metaobject when no row or declaration
answered, so `K.^can('add_method')`, `K.^can('compose')` and `Int.^can('mro')`
on a type object were true. Rakudo answers false: those are methods of the
metaobject, not of the type. `.^can` now answers only from the method table's
rows and the class's own declarations. That includes a grammar's tokens,
rules and regexes, which it finds through the same lookup `.^lookup` uses
(ADR-21132 D6 condition 3).

Part of #11276 and #21132.
