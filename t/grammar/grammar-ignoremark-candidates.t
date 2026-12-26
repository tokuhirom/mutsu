use Test;

# A proto whose candidates are whole-`:ignoremark` rules (`token n:sym<a> {:m
# 'x' | 'y' }`, the shape of Lingua::NumericWordForms' generated grammars).

plan 22;

grammar Numbers {
    token TOP { <n>+ % <sep> }
    token sep { \s+ | '-' }
    proto token n {*}
    token n:sym<two>    {:m 'doi' | 'două' }
    token n:sym<twelve> {:m 'doisprezece' | 'douăsprezece' }
    token n:sym<ten>    {:m 'zece' }
    token n:sym<plain>  { 'été' }
}

is Numbers.parse('doi zece')<n>.map(~*).join('|'), 'doi|zece', 'a subject without marks';
is Numbers.parse('două zece')<n>.map(~*).join('|'), 'două|zece', 'a subject with marks';
is Numbers.parse('doua zece')<n>.map(~*).join('|'), 'doua|zece', 'marks only in the pattern';
is Numbers.parse('dŏi zéce')<n>.map(~*).join('|'), 'dŏi|zéce', 'marks only in the subject';
is Numbers.parse('douăsprezece-doi')<n>.map(~*).join('|'), 'douăsprezece|doi',
    'the longest candidate wins';
is Numbers.parse('douăsprezece')<n>[0].from, 0, '.from of a candidate';
is Numbers.parse('doi două')<n>[1].from, 4, '.from after another candidate';
is Numbers.parse('doi două')<n>[1].to, 8, '.to counts the characters of the subject';
is Numbers.parse("doi zece\x[301]\x[302]")<n>[1].chars, 4, 'a grapheme of several marks is one character';
is Numbers.parse('été')<n>[0], 'été', 'a sibling without :m matches its marks';
nok Numbers.parse('ete'), 'and compares them';
nok Numbers.parse('trei'), 'no candidate';

class Actions {
    method TOP($/) { make $<n>.map(*.made).List }
    method n:sym<two>($/)    { make 2 }
    method n:sym<twelve>($/) { make 12 }
    method n:sym<ten>($/)    { make 10 }
}
is-deeply Numbers.parse('două douăsprezece zece', actions => Actions).made, (2, 12, 10),
    'the actions of the candidates run';
is Numbers.parse('două', actions => Actions)<n>[0].made, 2, 'and file their value';

# The proto as the start rule, and under a quantifier that gives back.
is ~Numbers.subparse('două zece', :rule<n>), 'două', 'the proto as the start rule';

grammar Backtrack {
    regex TOP { <w>+ 'b' }
    proto regex w {*}
    regex w:sym<a> {:m 'á' }
    regex w:sym<b> {:m 'b' }
}
is ~Backtrack.parse('aáb'), 'aáb', 'a quantified call gives an iteration back';
is Backtrack.parse('aáb́b')<w>.elems, 3, 'one per grapheme';

# Captures, look-around and case inside a candidate.
grammar Inner {
    token TOP { <i> }
    proto token i {*}
    token i:sym<cap>  {:m (e) (<[a..z]>+) }
    token i:sym<look> {:m <?before 'o'> . 'x' }
    token i:sym<case> {:m:i 'q' 'ü' }
}
is Inner.parse('été')<i>[1], 'té', 'a capture holds the text of the subject';
is Inner.parse('été')<i>[0].to, 1, 'and its position';
is ~Inner.parse('ôx'), 'ôx', 'a look-ahead ignores marks';
is ~Inner.parse('QU'), 'QU', ':m with :i';

# A rule reached again at the same place through the proto.
grammar Rec {
    token TOP { <e> }
    proto token e {*}
    token e:sym<paren> {:m '(' <e> ')' }
    token e:sym<leaf>  {:m 'a' }
}
is ~Rec.parse('((á))'), '((á))', 'a candidate that calls the proto';
