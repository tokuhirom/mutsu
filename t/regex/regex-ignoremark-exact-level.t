use Test;

# A mark-exact level inside a `:m` scope compares marks although the
# enclosing level ignores them (#18847): a group opened by `:!m`, every `|`
# branch of it included, and a codepoint escape (`\x[..]`, `\c[..]`). The
# match still reports the subject's own positions. Expected values are
# rakudo's.

plan 47;

sub m($r) { $r ?? ~$r !! 'Nil' }

# Explicit `[:!m ...]` levels.
is m("á" ~~ /:m [:!m a]/), 'Nil', '[:!m a] does not match á';
is m("a" ~~ /:m [:!m a]/), 'a', '[:!m a] matches a';
is m("á" ~~ /:m a/), 'á', 'the :m level around it still ignores marks';
is m("xáy" ~~ /:m x [:!m á] y/), 'xáy', 'exact level matching a mark';
is m("xay" ~~ /:m x [:!m á] y/), 'Nil', 'exact level rejecting a bare base';
is m("xay" ~~ /:m [:!m <[á]>]/), 'Nil', 'a character class in an exact level';
is m("xáy" ~~ /:m x <[á]> y/), 'xáy', 'a character class outside one';
is m("é" ~~ /:m [:!m e]/), 'Nil', 'precomposed é against an exact e';
is m("e\x[301]" ~~ /:m [:!m e]/), 'Nil', 'decomposed e + mark against an exact e';
is m("a\x[301]" ~~ /:m [:!m á]/), 'á', 'decomposed subject, precomposed exact literal';
is m("á" ~~ /:m [:!m "a\x[301]"]/), 'á', 'precomposed subject, decomposed exact literal';
is m("a\x[301]b" ~~ /:m [:!m a] b/), 'Nil', 'decomposed subject against an exact base';
is m("ab" ~~ /:m [:!m a] b/), 'ab', 'exact level then a :m atom';
is m("áb" ~~ /:m [:!m á] b/), 'áb', 'exact á then b';
is m("ááb" ~~ /:m [:!m á]+ b/), 'ááb', 'a quantified exact level';
is m("aáb" ~~ /:m [:!m á]+ b/), 'áb', '... which skips a bare base';
is m("ab" ~~ /:m [:!m á]+ | ab/), 'ab', 'an alternation around an exact level';

# `:!m` opens the whole group, every branch included.
is m("áb" ~~ /:m [:!m x | a] b/), 'Nil', 'a later | branch is exact too';
is m("bb" ~~ /:m [:!m á | b] b/), 'bb', '... and still matches exactly';
is m("áb" ~~ /:m [:!m x || a] b/), 'Nil', 'a || branch is exact';
is m("ab" ~~ /:m [:!m x || a] b/), 'ab', '... and matches its own letter';
is m("áb" ~~ /:m [:!m xy | a] b/), 'Nil', 'a | that is no character class is exact';
is m("ab" ~~ /:m [:!m xy | a] b/), 'ab', '... and matches its own letter';
is m("áéb" ~~ /:m [:!m á <?before é>] . b/), 'áéb', 'a look-ahead in an exact level';
is m("a" ~~ /:m [:!m á]/), 'Nil', 'an exact level never matches a bare base';

# With :i.
is m("Á" ~~ /:i :m [:!m a]/), 'Nil', ':i :m with an exact level';
is m("Á" ~~ /:i :m a/), 'Á', ':i :m without one';
is m("ÁB" ~~ /:m :i [:!m á] b/), 'ÁB', ':i still folds inside the exact level';

# Codepoint escapes are mark-exact under :m.
is m("á" ~~ /:m \x[61]/), 'Nil', '\x[61] does not match á';
is m("á" ~~ /:m \x[E1]/), 'á', '\x[E1] matches á';
is m("a" ~~ /:m \x[E1]/), 'Nil', '\x[E1] does not match a';
is m("áb" ~~ /:m [:!m \x[E1]] b/), 'áb', '\x[E1] in an exact level';
is m("áb" ~~ /:m \c[LATIN SMALL LETTER A] b/), 'Nil', '\c[...] is exact';
is m("á" ~~ /:m \c[LATIN SMALL LETTER A WITH ACUTE]/), 'á', '\c[...] of the accented letter';

# Positions and captures stay on the subject's own characters.
is "aáa".comb(/:m [:!m a]/).join(','), 'a,a', 'comb skips the marked letter';
is ("aáa" ~~ m:g/:m [:!m a]/).map(*.from).join(','), '0,2', 'm:g positions';
is ("áxá" ~~ m:g/:m [:!m á]/).map(*.from).join(','), '0,2', 'm:g positions of exact á';
{
    my $m = "zzxáyb" ~~ /:m x $<e>=[:!m á] (y) b/;
    is ~$m, 'xáyb', 'a named exact level matches';
    is "$m.from() $m.to()", '2 6', 'the match spans subject positions';
    is "$m<e>.from() $m<e>.to()", '3 4', 'the exact level spans its letter';
    is $m[0].from, 4, 'a capture after it starts after the letter';
}
{
    my $m = "áéb" ~~ /:m (a) ([:!m é]) b/;
    is "$m[0] $m[1]", 'á é', 'a :m capture next to an exact one';
    is "$m[0].from() $m[0].to() $m[1].from() $m[1].to()", '0 1 1 2', 'their spans';
}
{
    my $m = "xéy" ~~ /:m x (:!m é) y/;
    is ~$m[0], 'é', 'an exact capture group';
    is m("xey" ~~ /:m x (:!m é) y/), 'Nil', '... rejects the bare base';
}

# A pattern without an exact level is untouched.
is m("áb" ~~ /:m [a :!m b]/), 'áb', 'a later :!m does not make the group exact';
is m("áb" ~~ /x | :m [:!m á] b/), 'áb', 'an exact level in a :m branch';
