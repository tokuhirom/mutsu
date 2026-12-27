use Test;
plan 2;

grammar G {
    proto token word { * }
    token word:sym<short> { a }
    token word:sym<long> { ab }
}

is G.subparse("ab", :rule<word>), 'ab', 'LTM picks longest match';
is G.subparse("a", :rule<word>), 'a', 'LTM picks shorter match';
