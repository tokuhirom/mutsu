# `::("x")` does not find `$x`

`my $Int = 3; ::("Int")` answered 3. A name without a sigil now finds types,
constants, sigilless variables, enum keys and packages only; `::('$x')` and
`$::('x')` name the variable. `::('i')`, `::('Less')` and `OUR::('x')` follow
the same rule.
