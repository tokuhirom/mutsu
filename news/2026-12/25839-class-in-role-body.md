# A class in a role's body reads the role's value parameters

`role R[$k] { my class I { method m { $k } }; ... }`: the methods of `I` now
read the argument the role was composed with (they read `(Any)`). As in Rakudo
there is one `R::I` for every composition, and it sees the arguments of the last
one. A role with value parameters alone no longer adds them to the name of the
class, so a grammar declared in such a role parses again (#25839).

In a `my role`, a class nested in such a class is found, and a `sub` of the
class body reads the variables of that body.
