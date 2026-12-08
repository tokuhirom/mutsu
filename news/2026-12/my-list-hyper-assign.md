# A hyper assignment can follow a list declaration

`my ($chain, %client, $add) >>=<< $tuple;` (BlkMeV's `BlkMeV::Net`) did not
parse: a parenthesized declaration accepted `=`, `:=` and a loose
word-logical after it, but no hyper operator. A hyper assignment (`>>=<<`,
`»=«`, ...) right after the declaration now assigns the declared variables,
which BlkMeV needs to load (#20551).
