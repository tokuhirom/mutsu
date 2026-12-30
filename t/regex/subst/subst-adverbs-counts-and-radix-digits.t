use Test;

# Replacements that warn, matches at the end of a text under :m, adverbs of
# `.subst`, ranges without an end as counts, and the digits of `:2[...]`.

plan 53;

sub quietly-does(&code) {
    CONTROL { when CX::Warn { .resume } }
    code()
}

is quietly-does({ "abcabc".subst("a", Str) }), "bcabc", 'a type object as the replacement is empty';
is quietly-does({ "abc".subst(/b/, { Str }) }), "ac", '... also from a block';
is quietly-does({ "abc".subst(/b/, { Nil }) }), "ac", '... and Nil';
{
    my $warnings = 0;
    CONTROL { when CX::Warn { $warnings++; .resume } }
    my $text = "abc".subst(/b/, { Nil });
    is $warnings, 1, 'Nil warns once';
}

{
    $_ = "abc";
    is (S:g:m/$/x/), "abcx", 'S:g:m/$/ ends';
    is (S:g:m/<?>/x/), "xaxbxcx", 'an empty match under :m ends too';
    is (S:g:m/^/x/), "xabc", ':g:m with ^';
}

is "XXXX".subst("X", "y", :nth(2, 3, 9, 1)), "XyyX", ':nth is read up to the first match that is missing';
is "bb".subst(/b/, "x", :nth(3, 1)), "bb", '... which may be the first';
throws-like { "bbb".subst("b", "x", :nth(3, 1)) }, Exception, message => /'#1 after #3'/, 'an earlier match cannot be fetched';
throws-like { "bbb".subst("b", "x", :nth(2, 2)) }, Exception, message => /'#2 after #2'/, '... nor the same one again';
throws-like { "abc".subst("z", "x", :nth(0)) }, Exception, message => /'before :1st'/, ':nth(0) is refused without a match too';
throws-like { ~"abc".match(/b/, :nth("a")) }, X::Str::Numeric, ':nth("a") is no number';

is "a5b5".subst(5, "x", :nth(2)), "a5bx", 'a pattern that is a number takes adverbs';
is "a5b5".subst(5, { "<" ~ 1 ~ ">" }, :g), "a<1>b<1>", '... and a block';

is "abc".match(/b/, :c(-1)), Nil, ':c(-1) finds nothing';
is "abc".match(/a/, :pos(-1)), Nil, ':pos(-1) finds nothing';
is "abc".subst("a", "x", :c(-1)), "abc", '... in .subst';
nok "abc" ~~ m:c(-1)/b/, '... in m//';
{
    # A text whose graphemes are not its code points.
    my $combined = "x\x[301]abc";
    is $combined.subst(/b/, "X", :c(-1)), $combined, ':c(-1) of .subst with a combining character';
    is "\r\nabc".subst(/b/, "X", :c(-1)), "\r\nabc", '... and with a CRLF';
    nok $combined ~~ m:c(-1)/b/, '... in m//';
    nok $combined ~~ m:pos(-1)/x/, 'm:pos(-1) there';
    is $combined.match(/b/, :c(-1)), Nil, '... in .match';
    is $combined.subst(/b/, "X", :c(2)), "x\x[301]aXc", 'a count inside the text still finds it';
}

is-deeply "aba".split("b", 0..Inf).List, ("a", "a"), '.split with an endless limit';
is-deeply "a b c".words(1..*).List, <a b c>.List, '.words';
is-deeply "a\nb".lines(0..Inf).List, ("a", "b"), '.lines';
is-deeply "abcd".comb(2, 0..Inf).List, ("ab", "cd"), '.comb';
is-deeply words("a b", 0..*).List, ("a", "b"), 'words()';
is-deeply (1, 2, 3).head(1..*).List, (1, 2, 3), '.head';
is-deeply (1..*).head(Inf)[^2], (1, 2), '.head(Inf) of an endless range stays lazy';
is "abc".substr(1, 0..*), "bc", '.substr';

is :2[], 0, 'no digits';
is :2[1..3], 11, 'a range is the digits';
my @digits = 1, 0, 1;
is :2[@digits], 5, 'an array is the digits';
is :16[@digits, 5], 53, 'beside another digit it is its number of elements';
my $item = [1, 0, 1];
is :10[$item], 3, 'and so is an item';
is-deeply :2[1, 1.5], 3.5, 'a Rat digit';
is-deeply :2[1e0, 1], 3e0, 'a Num digit';
is-deeply :10[1.5, ".", 1], 1.6, 'a fraction after it';
is :1[1, 0, 1], 2, 'base 1';
is :0[1..3], 3, 'base 0';
throws-like { :10["z"] }, X::Str::Numeric, 'a text that is no number';
throws-like { :10[1, ".", 2, ".", 3] }, Exception, 'two dots';

throws-like ':10<.5>', X::Syntax::Malformed, 'a radix number starts with a digit';
throws-like ':45<-ff>', X::Syntax::Malformed, 'a malformed body wins over the radix';
throws-like ':45<ff>', X::Syntax::Number::RadixOutOfRange, 'a sound one does not';

throws-like { lc(/a/) }, X::Method::NotFound, 'lc of a regex';
throws-like { lines(*) }, X::Method::NotFound, 'lines of a Whatever';
throws-like { words(/a/) }, X::Method::NotFound, 'words of a regex';
throws-like { uniparse(*) }, X::Method::NotFound, 'uniparse of a Whatever';
throws-like 'codes("a")', X::Undeclared::Symbols, 'there is no routine codes';
