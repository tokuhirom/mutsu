# Imported multi subs and bare-type parameters take the light call path

A multi candidate with a bare type and no variable (`multi f(Int)`,
`multi numerical(Numeric:D $n, Num)`) always bound its arguments with the
general binder, and so did the winner of a multi family imported from a
module. Both now take the light call path (#22860).

For Math::NIntegrate's `numerical($n, Num)`, an imported call went from about
46,500 to 27,800 instructions, and the same call made in the module's own file
from about 29,000 to 12,200.
