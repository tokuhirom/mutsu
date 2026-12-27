use Test;
plan 2;

grammar G {
    proto token word { * }
    multi token word:sym<short> { a }
    multi token word:sym<long> { ab }
}

is G.subparse("ab", :rule<word>), 'ab', 'LTM picks longest match';
is G.subparse("a", :rule<word>), 'a', 'LTM picks shorter match';
