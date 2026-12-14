# An enum over a literal constant list is known to its own unit's parse

`constant @l = <GhA GhB>; enum GhColor (@l); say f GhB` died at compile time
with "Undeclared routine: GhB" (#22121): the enum's body is computed, so the
parser did not know its value names, and `GhB` was parsed as a routine call.

The parser already reads enum value names off literal bodies without running
them (word lists, `..` ranges, `X~` cross products). It now also records the
words of a `constant @x = ...` or sigilless `constant X = ...` whose
initializer is such a static list, and resolves `@x` / `X` in a computed enum
body to them. A list computed by a routine call still needs evaluation and
stays unknown to the parse.
