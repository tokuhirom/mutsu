# A grammar expression takes `is` and `does` clauses

A grammar written in expression position (`my $g = grammar G does R { ... }`,
`grammar :: is Base { ... }`) accepted only a name before its body, so any `is`
or `does` clause was a parse error ("Two terms in a row"). It now reads the
same clauses as a grammar statement: Grammar stays the parent unless an `is`
clause names one, and each `does` role is composed. Grammar::HTTP's ABNF test
files, which build their test grammar this way, now match rakudo.
