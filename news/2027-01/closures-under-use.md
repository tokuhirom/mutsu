# Blocks that read only their own parameter are cheaper to make

A block such as `-> %x { %x<k>:exists }`, `{ "<$^a>" }` or `-> $x { $x + 1 == 3 }` reads nothing of the scope around it. Making one no longer copies names of that scope when the block uses a subscript, `:exists`, `//`, `===` or an interpolation, or when it stands in a file with a `use`, where every operator asks for imported candidates first.
