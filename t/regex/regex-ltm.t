use Test;
plan 2;

grammar G {
    proto token word { * }
    multi token word:sym<short> { a }
    multi token word:sym<long> { ab }
}

is "ab" ~~ /<G::word>/, 'ab', 'LTM picks longest match';
is "a" ~~ /<G::word>/, 'a', 'LTM picks shorter match';
