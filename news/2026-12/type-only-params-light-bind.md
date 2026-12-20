# Nameless typed parameters take the light call paths

A parameter written as a bare type, with no name (`multi f(Numeric:D $n, Num)`,
`sub g(Int, $x)`), kept every call of its routine on the general binder. When
the type is a core type, the light positional path now binds it: the type is
still checked, with the same `'<anon>'` error message, and nothing can read
the binding from the body.

Math::NIntegrate's `numerical($n, Num)` multi, called in the same file, went
from about 41,600 to 22,900 instructions per call (4.7 µs to 2.7 µs).
