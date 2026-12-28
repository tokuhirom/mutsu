# Check the type before aliasing a native parameter

An `is rw` parameter of type `num` or `str` now checks the argument's
representation before the fast call path shares its cell. A call such as
`sub f(str $x is rw) { 1 }; f(my int $v)` fails before entering the sub.
All seven laws in RakuLaws S06-traits/native now hold (#24491).
