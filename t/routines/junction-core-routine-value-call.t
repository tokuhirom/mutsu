use Test;

# A core routine called through its code object threads a Junction argument by
# the same rules as a call by name (#24227).

plan 33;

is &sqrt(any(4, 9)).raku, 'any(2e0, 3e0)', '&sqrt(...)';
is &abs(any(-4, 9)).raku, 'any(4, 9)', '&abs(...)';
is &uc(any('a', 'b')).raku, 'any("A", "B")', '&uc(...)';
is &chars(any('a', 'bb')).raku, 'any(1, 2)', '&chars(...)';
is &chr(65 | 66).raku, 'any("A", "B")', '&chr(...)';
is &elems(any('a', 'b')).raku, 'any(1, 1)', '&elems(...)';
is &words(any('a b', 'c')).raku, 'any(("a", "b").Seq, ("c",).Seq)', '&words(...)';

{
    my &k = &sqrt;
    is k(any(4, 9)).raku, 'any(2e0, 3e0)', 'through a variable';
    my %h = root => &sqrt;
    is %h<root>(any(4, 9)).raku, 'any(2e0, 3e0)', 'through a hash element';
    my $j = any(4, 9);
    is &sqrt($j).raku, 'any(2e0, 3e0)', 'a Junction in a variable';
    is (&sqrt o &abs)(any(-4, 9)).raku, 'any(2e0, 3e0)', 'through a composition';
}
is any(4, 9).&sqrt.raku, 'any(2e0, 3e0)', '.&sqrt';
is (any(4, 9),).map(&sqrt).List.raku, '(any(2e0, 3e0),)', '.map(&sqrt)';
is ((any(-4, 9), 1)».&abs).List.raku, '(any(4, 9), 1)', '».&abs';

is &substr('abcd', 1, 1 | 2).raku, 'any("b", "bc")', 'a later argument';
is &round(1.55, 0.1 | 1).raku, 'any(1.6, 2)', 'the second of two';
is &sqrt(any(4, all(9, 16))).raku, 'any(2e0, all(3e0, 4e0))', 'nested';
is &sqrt(any()).raku, 'any()', 'empty';
like &atan2(1 | 2, 1 & 2).raku, /^ 'all(any('/, 'an all goes ahead of an any';
is &infix:<+>(any(4, 9), 1).raku, 'any(5, 10)', 'an operator';

is &so(any(0, 1)), True, '&so takes it whole';
is &not(any(0, 1)), False, '&not takes it whole';
is &prefix:<!>(any(0, 1)).raku, 'Bool::False', '&prefix:<!> takes it whole';
is &defined(any(1, Any)), True, '&defined takes it whole';
is &list(any(1, 2)).elems, 1, '&list takes it whole';
is &any(any(1, 2)).raku, 'any(any(1, 2))', '&any takes it whole';

# By name: a `+values` parameter takes the Junction whole, and `*%_` is no
# reason not to thread.
is list(any(1, 2)).raku, '(any(1, 2),)', 'list';
is unique(any(1, 2)).List.raku, '(any(1, 2),)', 'unique';
is squish(any(1, 2)).List.raku, '(any(1, 2),)', 'squish';
is words(any('a b', 'c')).raku, 'any(("a", "b").Seq, ("c",).Seq)', 'words';
is lines(any("a\nb", 'c')).raku, 'any(("a", "b").Seq, ("c",).Seq)', 'lines';

{
    sub flip($x) { "<$x>" }
    my &k = &flip;
    is k(any('a', 'b')).raku, 'any("<a>", "<b>")', "a program's own sub of the name";
    sub lc(Mu $x) { $x.^name }
    my &l = &lc;
    is l(any('a', 'b')), 'Junction', 'which may take the Junction whole';
}
