# A role parameterized by a value works as a type constraint

`my R[&code] $x = R[&code].new` died with "expected R[&code] but got R[Sub]". A
routine, a constant, an enum value, `True`, `Inf`, a variable or a list as the
argument of a role now means its value where a type goes too: in the
declaration of a variable, an attribute or a parameter.
