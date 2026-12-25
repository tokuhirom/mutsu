# An unknown trait stops the compilation

`sub f($x) is foo { }` was accepted without a word. An `is` trait that no `trait_mod:<is>` takes is
now refused before the program runs, on subs, methods, parameters, attributes and variables, and also
in code that is never reached. A program that uses a module other than `Test` is not checked this way,
since the module may bring the trait.

`my %h is Hash[Int]` and `my @a is Array[Int]` ignored the type in brackets and took any value. They
now check what is stored, as `my Int %h` does.

Error reports are closer to rakudo's:

- "Malformed initializer" and the like name their file and line, and a syntax error in a file run by
  `EVALFILE` names that file instead of the caller's.
- Assigning an untyped array or hash where a typed one is wanted says that it must be typed explicitly.
- The backtrace of an anonymous `sub` no longer calls it a block.
