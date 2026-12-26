# A "..." in a regex reads what the regex declares

`"a5" ~~ / a :my $x = 5; "$x" /` did not match: the string was read before the
match, where `$x` has no value. It is read where the match reaches it now, so it
sees the variables, constants and routines of the regex and what its code
assigned to them.

A regex that declares a variable can also be used as `<$i>` in another one:
`my $i = rx/ a :my $x = 5; $x /; "ba5" ~~ / b <$i> /` was refused with
"Variable '$x' is not declared".
