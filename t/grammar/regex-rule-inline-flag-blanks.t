use Test;

# The blanks behind `:i` in a rule are not a call of `<.ws>`, so the literal
# behind them still counts for the longest token.
plan 5;

grammar Unicode {
    token ws { <!ww>[ ' ' ]* }
    token id { <[a..zA..Z]>+ }
    proto rule t {*}
    rule t:sym<id> {<id>}
    rule range {:i 'U+' '2' }
    rule t:sym<range> { <range> }
}
is Unicode.subparse('U+2??a', :rule<t>).Str, 'U+2', 'the longer rule wins behind :i';
is Unicode.subparse('u+2', :rule<t>).Str, 'u+2', '... and it ignores the case';
is Unicode.subparse('Us', :rule<t>).Str, 'Us', 'the other candidate still matches';

grammar Letters {
    token ws { <!ww>[ ' ' ]* }
    proto rule t {*}
    rule t:sym<a> {<[a..z]>+}
    rule t:sym<b> { :i 'a+x' }
}
is Letters.subparse('a+x', :rule<t>).Str, 'a+x', 'blanks on both sides of :i';
nok (grammar { token ws { <!ww>' '* }; rule t { :i 'a-' } }).subparse(' a-', :rule<t>),
    'no blank is skipped before the first atom';
