# Code of a role means the variables around the role

`my $v = 1; role R { method m { EVAL q{$v++} } }; class C does R { my $v = 50 }`
changed the `$v` of the class. An `EVAL`, a symbolic lookup, a token and the
defaults in a role now mean the variables around the role, as its methods do.
The same holds for the arguments and defaults of a rule that a grammar inherits.

A type that the role's body declares beside a variable of the same name
(`my role Mark { }; my $Mark`) is now the one that its subs check their
parameters against, and a variable's declared element type is kept when the
role's subs close over it.
