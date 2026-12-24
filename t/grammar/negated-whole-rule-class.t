use Test;

# `<-ws>` is a character at which the rule `ws` does not match, also with other
# parts beside it (#23669). Measured on rakudo 2026.11.

plan 12;

nok "a b" ~~ / <-ws>+ /, '<-ws> matches no character next to a word boundary';
is (" ab" ~~ / <-ws> /).Str, 'b', '... but one inside a word';
is ("abc def" ~~ / <-ws>+ /).Str, 'bc', '<-ws>+';
is ("ab" ~~ / <-wb> /).Str, 'b', '<-wb>';
is ("abc" ~~ / <-wb>+ /).Str, 'bc', '<-wb>+';
is ("abc" ~~ / <-ww>+ /).Str, 'a', '<-ww>+';
is ("abc" ~~ / <-ws-[b]>+ /).Str, 'c', 'before another part';
nok "a c" ~~ / <-[b]-ws>+ /, 'after another part';
is ("abc d" ~~ / <+[a..z]-ws>+ /).Str, 'bc', 'taken from a class';
is ("ab" ~~ / <-ws> /).hash.elems, 0, 'it captures nothing';
{
    grammar OwnWs { token TOP { <-ws>+ }; token ws { "x" } }
    is OwnWs.parse("abc").Str, 'abc', "a grammar's own ws";
    nok OwnWs.parse("axc"), '... is the one taken away';
}
