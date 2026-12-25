use Test;

# `<at(EXPR)>` in all its spellings, and comments between the parts of a
# character class (#24151).

plan 12;

is ("abcde" ~~ / <at(2)> . /).Str,   "c", '<at(2)>';
is ("abcde" ~~ / <?at(2)> . /).Str,  "c", '<?at(2)>';
is ("abcde" ~~ / <!at(0)> . /).Str,  "b", '<!at(0)>';
is ("abcde" ~~ / <.at(2)> . /).Str,  "c", '<.at(2)>';
nok "abcde" ~~ / b <.at(3)> . /,          'at the wrong position';
{
    my $n = 2;
    is ("abcde" ~~ / <.at($n)> . /).Str,     "c", 'a variable';
    is ("abcde" ~~ / <!at($n - 2)> . /).Str, "b", 'an expression';
}
{
    my grammar G { token at($x) { b }; token TOP { a <.at(3)> } }
    is G.parse("ab").Str, "ab", 'a token of that name goes first';
}

is ("acb" ~~ / <[ a b ] #`(and) + [ c ]> + /).Str, "acb", 'a comment before +';
is ("acb" ~~ / <[ a b ] + #`[x] [ c ]> + /).Str,   "acb", 'a comment after +';
is ("ab" ~~ / <[ab] #`(and) - [ b ]> + /).Str,     "a",   'a comment before -';
is ("acb" ~~ / <[ab] + [c] #`(z) > + /).Str,       "acb", 'a comment at the end';
