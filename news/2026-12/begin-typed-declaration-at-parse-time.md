# A typed `BEGIN my T $x = ...` runs at parse time

A bare `BEGIN` that declares one typed variable, plain but for its type
(`BEGIN my Int $x = 5`, `BEGIN my Str @a = ...`, `BEGIN my uint8 @a = ...`),
now runs when the parser reaches it, as an untyped one already did
(ADR-20414). The run starts the variable from its typed container, so a value
of the wrong type fails at BEGIN time, and with no initializer the variable
holds its type object.

This also fixes a wrong answer: a scalar that a bare `BEGIN my $x = ...`
declared became read-only once a later `BEGIN` reached it
(`BEGIN my $x = 5; BEGIN say $x; $x = 7` died with "Cannot assign to an
immutable value"). The declared scalar is now kept in a container, at the
top level and in a nested scope.
