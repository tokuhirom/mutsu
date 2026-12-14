# A nested BEGIN sees its block's `my class` declared with a header

Once a `BEGIN` of the unit is left to the prologue (one the parse-time loader
declines, such as one naming a grammar with tokens), the nested `BEGIN`s after
it are lifted into the unit's prologue too. A type its block declares ahead
of it is then repeated in the lifted body's block. A declaration with a
header (`my class L4:ver<4> { }`, a class wrapped in its meta setters) was not
counted as one of the block's types, so the lifted `BEGIN` read `L4` as a bare
word (`Str`) and saw an outer class of the same name instead (#22141).

The prologue's walk now records the type inside such a header group as a type
of its scope, exactly as it does for a bare declaration.
