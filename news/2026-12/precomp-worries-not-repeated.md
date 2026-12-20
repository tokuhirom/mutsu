# A precompiled module's warnings are not repeated on every load

A module's compile-time worries ("Potential difficulties: ...") were printed
on every run that loaded it, because a load from the precompilation cache
replayed them. As in rakudo, they are now reported only by the compile that
produces the cache; later loads are silent. This removes the five-line
warning that Data::Generators printed on every run of Anton's Quantile
benchmark (#22945).
