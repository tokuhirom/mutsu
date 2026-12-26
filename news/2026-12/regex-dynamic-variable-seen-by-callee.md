# A regex's `:my $*x` is seen by the regexes it calls

A dynamic variable that a `my regex` declares with `:my $*x = ...` was only
visible in the regex itself unless a grammar was being parsed: a regex it called
died with "Dynamic variable $*x not found". The declaration now belongs to the
call, as in Rakudo, also inside a group, in `.subst` and `.match`, and in a
lexical regex of a grammar (#24353).
