# Methods with optional or `UInt` parameters take the light call frame

A method call that omits an optional positional parameter with a constant
value (`method m($a, $k = 2)`, `method m($a, $b?)`) now runs in the same light
frame as one without optional parameters. So does a method with a `UInt`
parameter, or a `subset` that is one integer comparison.
