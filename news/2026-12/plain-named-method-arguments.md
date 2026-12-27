# Cheaper named arguments in method calls

A remembered method call checks its named arguments again each time. For a
plain `:$x` parameter it now compares the name and looks at the value once,
where it used to work out from the signature again what the parameter takes.

`my Str $x` in a routine whose other subs use `$x` starts the variable with
one store under its name; it used to go through every alias a package or file
variable could have.
