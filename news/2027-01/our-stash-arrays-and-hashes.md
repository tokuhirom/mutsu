# `@OUR::v` and `%OUR::h` mean the package the code is written in

In a module, `@OUR::v` and `%OUR::h` read the program's `our @v` and `our %h` when it had them, in a class's methods too. They now mean the containers of the module or class, as `$OUR::s` did in a module, and `::('@OUR::v')` finds them.
