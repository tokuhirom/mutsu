# A package with closed defaults composes at parse time too

A declarative package composes when the parser closes it, so a `BEGIN` after
it can name it (#20243). Until now that held only when every default its
declaration evaluates was a literal. A typed attribute (`has Bool $!flag`) gets
its type object as a seeded default, and a multi candidate may carry
`where *.not`. Either one kept the package on the run-time registration, and
with it every `BEGIN` that named it.

Any closed expression now counts: one that reads no variable, routine or term
of the unit, only literals, core types and constants, methods and operators.
Text::CSV's BEGIN-time alias of a multi method
(`X.^add_method('alias', X.^find_method('m'))`) now runs at parse time.
