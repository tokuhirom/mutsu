# `EVAL` sees a module's code variables, and `temp` saves them

The code of an `EVAL` in a sub of a module can now use a `my &f` of the module's
body, as it could a `my $x` or a `sub`; before, the call was refused as an
undeclared routine. `temp &f = …` and `let &f = …` work for code variables. Only
a routine or a read-only parameter is still refused.
