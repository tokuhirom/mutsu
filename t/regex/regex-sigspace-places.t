use Test;

# Where a blank in the source of a `rule` or a `:s` regex matches whitespace.

plan 40;

# A rule that is not called by name: at the end of a group or a branch.
is ~("a a" ~~ rule { [a ]+ }), "a a", 'blank before the bracket of a repeated group';
is ~("a b a b" ~~ rule { (a b )+ }), "a b a b", 'blank before the bracket of a repeated capture';
is ~("a b" ~~ rule { [a | b]+ }), "a b", 'blank before a pipe only';
is ~("a b" ~~ rule { [ a | b ]+ }), "a b", 'blanks after each branch';
is ~("a b" ~~ rule { a }), "a ", 'blank at the end of a rule';
is ~("a b" ~~ rule {a}), "a", 'no blank at the end of a rule';
is ~("a b" ~~ rule { b | a }), "a ", 'blank after the last branch';
is ~("a a a" ~~ rule { a * }), "a a a", 'blank before a quantifier';
is ~("a b" ~~ rule { ( a ) b })[0], "a ", 'the capture holds its blank';
is ~("a b" ~~ rule { $<x>=[ a ] b })<x>, "a ", 'so does a named group';
{
    my $r = rule { [a ]+ };
    is ~("a a" ~~ $r), "a a", 'a rule in a variable';
    my rule named { [a ]+ }
    is ~("a a" ~~ &named), "a a", 'a rule matched through its code object';
    is ~("a a" ~~ /<named>/), "a a", 'a rule called by name';
}

# The branches of a `:s` regex.
is ~("a b" ~~ m:s/a | b/), "a ", ':s, blank before a pipe';
is ~("a b" ~~ m:s/a|b/), "a", ':s, no blank before a pipe';
is ~("a b" ~~ m:s/a || b/), "a ", ':s, blank before a double pipe';
is ~("a b" ~~ m:s/ a & a /), "a ", ':s, blank after a conjunct';

# The pattern of a lookaround.
is ~("a b" ~~ rule { <?before a b> a }), "a ", 'blank in a lookahead';
nok "ab" ~~ rule { <?before a b> a }, 'which needs the whitespace';
nok "ab" ~~ rule { <?before a > a }, 'blank at the end of a lookahead';
is ~("ab" ~~ rule { <?before a> a}), "a", 'no blank at the end of a lookahead';
nok "a b c" ~~ rule { a <!before b c> b }, 'blank in a negated lookahead';
is ~("a b" ~~ rule { a <?after a > b }), "a b", 'blank in a lookbehind';
is ~("a b" ~~ rule { <.before a b> a }), "a ", 'the spelling with a dot';
is ~("a > b" ~~ rule { <?before a '>' b> a }), "a ", 'a quoted bracket in a lookahead';
is ~("a > b" ~~ rule { <?before a <[>]> b> a }), "a ", 'a class with a bracket in a lookahead';
is ~("a b" ~~ m:s/<?before a b> a/), "a", ':s, blank in a lookahead';
nok "ab" ~~ m:s/<?before a b> a/, ':s, which needs the whitespace';
is ~("ab" ~~ rule { :!s <?before a b> a }), "a", 'no blanks count after :!s';
is ~("ab" ~~ token { <?before a b> a }), "a", 'nor in a token';

# The markers of the match.
is ~("a b c" ~~ rule { a <( b )> c }), "b ", 'blank before the end marker';
is ~("a b c" ~~ rule { a <(b)> c }), "b", 'no blank before the end marker';
is ~("a b c" ~~ rule { <( a b )> c }), "a b ", 'blank between the markers';
is ~("a b c" ~~ rule { a <( b c }), "b c", 'the start marker alone';
is ~("a b c" ~~ rule { a b )> c }), "a b ", 'the end marker alone';

# Code in the pattern: its blanks are not the pattern's.
is ~("a b c" ~~ rule { a $( "b" ) c }), "a b c", 'blanks in $( )';
is ~("a b c" ~~ rule { a @( <b d> ) c }), "a b c", 'blanks in @( )';
is ~("a ) c" ~~ rule { a $( ")" ) c }), "a ) c", 'a quoted bracket in $( )';
is ~("a b" ~~ rule { a <?before $( "b" )> b }), "a b", '$( ) in a lookahead';
is ~("a c" ~~ rule { a $( "b" )? c }), "a c", '$( ) with a quantifier';
