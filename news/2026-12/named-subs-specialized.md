# Subs with named parameters run specialized bodies

A sub or `multi` candidate with named parameters, such as
`sub f($a, :$scale = 2)`, now enters its type-specialized body directly once it
is warm: the arguments are put in parameter order without opening a frame.
A specialized body can also call such a sub, or a `multi`, by name itself.
