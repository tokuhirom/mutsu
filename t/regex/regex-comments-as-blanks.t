use Test;

# A comment in a regex is a blank: significant in a rule, and looked past
# before a quantifier or a separator.

plan 27;

is ~("a b" ~~ rule { a #`(x) b }), "a b", 'a bracketed comment between two atoms of a rule';
is ~("a b" ~~ rule { a#`(x)b }), "a b", 'a comment alone is whitespace';
nok "ab" ~~ rule { a#`(x)b }, 'which the text needs';
is ~("a b" ~~ rule { #`(x) a b }), "a b", 'a comment at the start';
is ~("a b" ~~ rule { a #`((x y)) b }), "a b", 'doubled brackets';
is ~("a b" ~~ rule { a #`(it's) b }), "a b", 'a quote in a comment';
is ~("a b" ~~ rule { a #`<x> b }), "a b", 'angle brackets';
is ~("a b" ~~ rule { [ a #`(x) | c ] b }), "a b", 'a comment before a pipe';
is ~("a b" ~~ rule { <?before a #`(x) b> a }), "a ", 'a comment in a lookahead';
is ~("a b" ~~ rule { a # it's
    b }), "a b", 'a line comment';
is ~("a a" ~~ rule { a #`(x) + }), "a a", 'a rule, before a quantifier';
is ~("a a" ~~ rule { a # x
    + }), "a a", 'a rule, a line comment before a quantifier';
{
    my rule r { a #`(x) b }
    is ~("a b" ~~ /<r>/), "a b", 'a rule called by name';
}

is ~("aa" ~~ /a#`(x)+/), "aa", 'a comment before a quantifier';
is ~("aa" ~~ /a #`(x) +/), "aa", 'with blanks around it';
is ~("aa" ~~ /[a] #`(x)+/), "aa", 'after a group';
is ~("aa" ~~ /<alpha> #`(x) +/), "aa", 'after a subrule';
is ~("aa" ~~ /\w #`(x) **2/), "aa", 'before a count';
is ~("aa" ~~ /\w ** #`(x) 2/), "aa", 'inside a count';
is ~("a,a" ~~ /a+ #`(x) % ','/), "a,a", 'before a separator';
is ~("aa" ~~ /a # x
    +/), "aa", 'a line comment before a quantifier';
is ~("a a" ~~ m:s/a#`(x)a/), "a a", ':s, a comment alone';

is ~("a#b" ~~ rule { a'#'b }), "a#b", 'a quoted hash is no comment';
is ~("a # b" ~~ rule { a \# b }), "a # b", 'nor an escaped one';
is ~("a # b" ~~ rule { a <[#]> b }), "a # b", 'nor one in a class';
is ~("a#" ~~ / a { my $x = '#' } \# /), "a#", 'nor one in a block';
is ~("a#" ~~ / :my $x = '#'; a $x /), "a#", 'nor one in a declaration';
