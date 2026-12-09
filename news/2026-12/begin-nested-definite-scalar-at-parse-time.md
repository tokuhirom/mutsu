# A nested `BEGIN` reaching a `:D` scalar runs at parse time

A `BEGIN` in a block or a routine that reaches a `:D` scalar of a scope around
it (`{ my Int:D $x = 3; BEGIN say $x.raku }`) now runs when the parser reaches
it (ADR-20414). As on rakudo, the scalar then holds its nominal type object.
The declaration's run-time initializer overwrites whatever the `BEGIN` left
in it, so the replay where the `BEGIN` stood no longer binds anything to it.
