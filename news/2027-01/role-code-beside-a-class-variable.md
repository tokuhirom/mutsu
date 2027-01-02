# Code of a role means the variables around the role

`my $v = 1; role R { method m { EVAL q{$v++} } }; class C does R { my $v = 50 }`
changed the `$v` of the class. An `EVAL`, a symbolic lookup, a token and the
defaults in a role now mean the variables around the role, as its methods do.
The same holds for the arguments and defaults of a rule that a grammar inherits.
