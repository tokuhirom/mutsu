# Undeclared variables in class bodies, `our` anywhere in a role

`class C { { my $r = 1 }; say $r }` is refused when it is compiled, as the
same code outside a class is; it used to read an undefined value. A
declaration that installs a package symbol is refused at any depth of a role
(`role R { method m { our $x = 1 } }`, a `class` or `constant` in a method),
where only the role's own statements were checked.
