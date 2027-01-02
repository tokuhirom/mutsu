# A module's role keeps its own variables beside those of the file

When a class composes a role of a module, the body of the role runs in the program that uses the module. A `my &v`, or a `my $s` assigned in a later statement, then wrote the variable of that name of the module's file, and the methods of the role did not find it (`Unknown function: v`). The variables that the body declares are its own now.
