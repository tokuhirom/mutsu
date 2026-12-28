# Declarations Rakudo refuses while it compiles are refused before the program runs

- A placeholder in a `sub` or `method` literal with a signature
  (`my $x = sub ($b) { $^a }`) stops the compilation. It used to die only when
  the literal was reached.
- The value of a computed `is default(...)` of an attribute
  (`has int $.a is default(3+0)`) is checked when the class is compiled.
- `my (@!, $b); my (@!, $c)` in one scope is a redeclaration of `@!`.
- Errors about a placeholder in a method, the default of a variable or an
  attribute, `my foo (3)` and `my ($!, $!)` point at the place Rakudo points at.
