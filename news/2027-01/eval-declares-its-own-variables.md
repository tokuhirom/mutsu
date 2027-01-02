# A variable declared in an EVAL is its own

`EVAL 'my $s = 7'` inside a sub overwrote the variable `$s` of the file around
the sub. The same held for arrays, hashes, constants, `state` variables and
code variables (`my &c := { ... }`). Each of them is now a variable of the
`EVAL` alone.
