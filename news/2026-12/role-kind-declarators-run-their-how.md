# Role- and grammar-kind package declarators run their metaclass

A declarator a module adds through `EXPORTHOW::DECLARE` can name a role or a
grammar metaclass. For a role metaclass only `compose` ran, and it ran again
each time the block around the role was entered. Now `new_type`, `add_role`,
`add_parent`, `add_attribute` and the `add_method` family of the metaclass run
too, once per declaration, as in Rakudo: a method or an attribute they add, and
a `.wrap` they do, reach the classes that compose the role. A declarator with a
`Metamodel::GrammarHOW` declares a grammar, with `.parse`, instead of a plain
class (#9926).

In a bare block, a class written with such a declarator was built three times,
and a `use` of the declarator's module inside the block made every `BEGIN` of
the block run twice. Both now happen once.
