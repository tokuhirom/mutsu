# Classes in modules read their own variables

A method of a class in a module read and wrote the module's `my $c` where the class declares a `my $c`
or an `our $c` of its own. It now reads the variable of its class, as it did in the main program, also
in a closure, in an `EVAL` and in a file without `unit` (#25921).
