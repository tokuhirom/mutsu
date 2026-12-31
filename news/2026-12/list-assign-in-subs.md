# `($a, $b) = ($b, $a)` in a sub, and `self` beside an enum value of the name

A list assignment to scalars died with "Cannot modify an immutable Int" in a
sub short enough for the typed-register path, and in every nested sub that
assigned the variables of an enclosing one. A nested sub's `self` answered an
enum value called `self` where the class or the file declares one.
