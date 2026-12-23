# Writes through the lists of `.rotor` and `.batch` reach the array

`.[0]++ for @a.rotor(2)`, `for @a.batch(2) -> @p { @p[0] = 9 }`, `for @a.rotor(2) -> ($x is rw, $y) { $x = 9 }` and `@a.rotor(2)[0][0] = 9` write the elements of `@a`; they died or changed a copy.
