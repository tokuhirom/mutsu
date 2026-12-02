use Test;

# Inside a substitution's replacement block, `$0`, `$1`, ... are the Matches
# `$/[0]`, `$/[1]`, ... hold: `Nil` for a capture that took no part in the
# match (the other alternation branch won, an unmatched `(x)?`), an Array
# for a quantified group (#19862). Every expected value was checked against
# rakudo.

plan 9;

is "a1b".subst(/ [(\d)|b] /, { ($0 // "none") ~ "!" }, :g), 'a1!none!',
    'a capture of the losing alternation branch is undefined';
is "ab".subst(/ a (x)? b /, { ($0 // "none") ~ "!" }), 'none!',
    'an unmatched optional capture is undefined';
is "ab".subst(/ a (x)? b /, { $0.raku }), 'Nil', '...and is Nil';
is "a1".subst(/ a (\d) /, { $0.^name }), 'Match', 'a matched capture is a Match';
is "xa1".subst(/ a (\d) /, { $0.from }), 'x2', '...with its position in the string';
is "a12".subst(/ a (\d)+ /, { $0.^name ~ $0.elems }), 'Array2',
    'a quantified capture is an Array of Matches';
is "a1".subst(/ a $<n>=(\d) /, { $<n>.^name }), 'Match', 'a named capture is a Match';
is "a1 b2".subst(/ (\w) (\d) /, { "$1$0" }, :g), '1a 2b', 'captures interpolate as text';

my $s = "k9";
$s ~~ s/ (\w) [(\d)|x] /{ $1 // 'none' }/;
is $s, '9', 's/// with a code replacement sees the Match too';
