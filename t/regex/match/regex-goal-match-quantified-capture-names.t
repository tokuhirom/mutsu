use Test;

# A named capture under a quantifier inside a `~` goal match is a list,
# also when an enclosing alternation takes another branch (ADT's
# `'[' ~ ']' [ $<typevar>=<.ident> ]+ | ''` rule).

plan 6;

grammar G1 { token TOP { '[' ~ ']' [$<a>=x]+ | '' } }
is-deeply G1.subparse("b")<a>, [], 'untaken goal-match branch leaves a quantified alias an empty list';

grammar G2 { token TOP { '[' ~ ']' [$<a>=<.ident>]+ | '' } }
is-deeply G2.subparse("b")<a>, [], 'same for an alias of a silent subrule';

"b" ~~ / '[' ~ ']' [$<a>=x]+ | '' /;
is-deeply $<a>, [], 'same in a plain regex';

grammar G3 { token TOP { '[' ~ ']' [<x=ident> ','?]+ } }
my $m = G3.parse("[ab,cd]");
is $m<x>.elems, 2, 'a taken goal match collects every iteration';
is ~$m<x>[1], 'cd', 'second iteration';

grammar G4 { token TOP { '(' ~ ')' $<v>=\d | '' } }
nok G4.subparse("b")<v>.defined, 'an unquantified alias in an untaken goal match stays absent';
