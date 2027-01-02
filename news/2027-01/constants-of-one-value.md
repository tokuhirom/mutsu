# A parameter with a constant's value stays the parameter

In a module with `constant KV = 66` and an `enum E (KV => 87)` in a package
inside it, a term that code of the package bound itself (`-> \KV { ... }`,
`my \KV = 66`) was read as the enum key when it happened to hold 66 too. A term
is now told from the file's constant by where it was declared.

A default that writes through a term (`has $.a = COUNT++`) writes to the
variable of its own module again, also where the program has a term of that
name with an equal value.

`.new` of a class whose defaults name constants of its module looks the names
up once instead of for every object.
