# Methods from roles are called as fast as a class's own

A method a class got from a role, whether through `does` or by mixing a
role into an object with `but` or a runtime `does`, always took the
general, slower way to set up its call. It now takes the same light frame
as a method the class declares itself, as long as it does not use the
role's type parameters. A small method called through a role costs about
one sixth less. XML::Class, which mixes a role into every XML element, parses
Audio::Hydrogen's song file with about 4% fewer instructions.
