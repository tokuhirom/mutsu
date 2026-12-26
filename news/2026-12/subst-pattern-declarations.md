# The replacement of `s///` sees what the pattern declares

`s/ :my $x = "z"; a /{$x}/` was refused because `$x` was "not declared". The
replacement reads the variables, constants and routines of the pattern now, with
the values they have at the end of each match. They stay in scope after the
substitution, as those of a match do.
