# A package reads the nearest constant of a name, imported or its own

A constant (`constant KV`, or a `my \KV`) that one package, class or module body of a file
imports or declares no longer answers for another body of the file, nor for a constant of
that name in the program that loads the module. A class that repeats an import the file has
made already reads its own import, and an `our sub` in a class reads what the class
imported rather than what the package around it did.
