# An attribute's default reads the constant nearest to it

In a module used by a program with a constant or an enum value of the same
name, the default of an attribute could read the wrong one:

- A constant that holds no literal (`constant KV = [4]` in `module A`, read by
  `has $.j = KV` of a class there) was the program's.
- A parameter, sigilless variable or constant declared inside the default
  (`has $.a = (-> \KV { S/x/{KV}/ given "axb" }(56))`) lost to the module's.
- After an object was made, a closure of the program could read the constant of
  the module that its default had read.
- An `our sub` of a class read the program's enum value instead of the constant
  that the package imports.
