use Test;

# https://github.com/tokuhirom/mutsu/issues/23498

plan 64;

# A decimal code point in \c and \C.
is ~("A" ~~ /\c[65]/), "A", '\c[65]';
is ~("AAB" ~~ /\c65+/), "AA", '\c65 takes a quantifier';
is ~("AB" ~~ /\c[65,66]/), "AB", '\c[65,66] is a run of characters';
is ~("a1" ~~ /\c[97, DIGIT ONE]/), "a1", 'a number beside a name';
is ~("Aé" ~~ /\C[65]/), "é", '\C[65]';
nok "A" ~~ /\C65/, '\C65';
is ~("ab" ~~ /"\c[97]b"/), "ab", '\c[97] in a quoted string';

# Classes are added and taken away from left to right.
sub chosen($rx) { ("a".."j").grep($rx).join }
is chosen(/<-[a d..e] +[c e] -[a..b d f] +[a c..d i]>/), "acdeghij", 'a sum that starts negative';
is chosen(/<-[a] +[a] -[b] +[b] -[c]>/), "abdefghij", 'a negative start, united and cut again';
is chosen(/<-:Lu -[b] +[b] -[c]>/), "abdefghij", 'with a property first';
is chosen(/<[a..d] -[b] +[b f]>/), "abcdf", 'a positive start';

# :i and :m hold from where they are written.
is ~("AbC" ~~ /:i ab :!i C/), "AbC", ':i, then :!i';
nok "Abc" ~~ /:i ab :!i C/, 'what follows :!i is compared exactly';
nok "ABC" ~~ /ab :i c/, 'what stands before :i is compared exactly';
is ~("abC" ~~ /ab :i c/), "abC", 'what follows :i is not';
is ~("AbCd" ~~ /:i ab :!i C :i D/), "AbCd", 'on, off and on again';
is ~("AbC" ~~ /:ignorecase(1) ab :i(0) C/), "AbC", 'with a number';
is ~("AbC" ~~ /:i a <[b]> :!i <[C]>/), "AbC", 'on classes';
is ~("ábC" ~~ /:m ab :!m C/), "ábC", ':m, then :!m';
nok "ábć" ~~ /:m ab :!m c/, 'what follows :!m compares marks';
nok "ábć" ~~ /ab :m c/, 'what stands before :m does too';
is ~("xÁbć" ~~ /x [:i:m ab :!m ć]/), "xÁbć", 'inside a group';
is ~("AaaC" ~~ /:i a+ :!i a C/), "AaaC", 'a quantifier gives back across the switch';
is ~$_, "AbCd", 'captures keep their numbers' given "AbCd" ~~ /:i (a) b :!i (C) :i d/;
is "$0$1", "AC", '$0 and $1';
is ~("AbC" ~~ /:my $x = "C"; :i ab :!i $x/), "AbC", 'a declaration is seen after the switch';

# :m:g finds matches that touch.
is ("ḅc̣bóaa" ~~ m:m:g/ạ/).map(*.from), (4, 5), 'm:m:g with a mark before the matches';
is ("ạàa" ~~ m:g:m/a/).elems, 3, 'three in a row';
like ("ḅc̣bóaa" ~~ m:m/aa/).raku, / ':from(4), :pos(6)' /, '.raku counts characters';
like ("a\r\nb" ~~ /b/).raku, / ':from(2), :pos(3)' /, 'and a CRLF is one';

# Properties.
is "五".match(/<:NumericValue(0..5)>/), "五", 'NumericValue of an ideograph';
is ("五Ⅳ½¾7٣x".comb).grep(/<:NumericValue(3..10)>/), <五 Ⅳ 7 ٣>, 'NumericValue with a range';
is ("五Ⅳ½4".comb).grep(/<:NumericValue(4)>/), <Ⅳ 4>, 'NumericValue with a number';
is ("0²/³a".comb).grep(/<:bc<EN>>/), <0 ² ³>, 'Bidi_Class EN';

# <at(N)> captures as a subrule call does.
is ("abc" ~~ /<at(1)> b/).hash.keys, "at", '<at(1)>';
is $<at>.from, 1, 'where it stood';
is ("abc" ~~ /<.at(1)> b/).hash.elems, 0, '<.at(1)>';
is ("abc" ~~ /<?at(1)> b/).hash.elems, 0, '<?at(1)>';
is ("abc" ~~ /<x=.at(1)> b/).hash.keys, "x", '<x=.at(1)>';
is ("abc" ~~ /<x=at(1)> b/).hash.keys.sort, <at x>, '<x=at(1)>';

# Digits of any script name a capture.
"a b" ~~ /(\w) \s (\w)/;
is $١, "b", '$١ is $1';
is $٠, "a", '$٠ is $0';
is "<$١>", "<b>", 'in a string';
my $x١ = 3;
is $x١, 3, 'a name that ends in such a digit is an ordinary one';

# $0 is the object $/[0] is.
"ab" ~~ /(.)(.)/;
ok $0 === $/[0], '$0 === $/[0]';
ok $1 === $/[1], '$1 === $/[1]';

# :nth with a sequence that has no end.
is ("abcdefg" ~~ m:nth(2,4...*)/./).join, "bdf", 'm:nth(2,4...*)';
{
    (my $s = "ooooo") ~~ s:nth(2,4...*)/o/x/;
    is $s, "oxoxo", 's:nth(2,4...*)';
}
is "oooooo".subst(/o/, "x", :nth(1,3...*)), "xoxoxo", '.subst(:nth(1,3...*))';
is "abcabc".match(/a|b/, :nth(2,4...*)).join, "bb", '.match(:nth(2,4...*))';

# An endless list is searched only as far as needed.
is ("a","b"...*) ~~ /c/, "c", 'an endless sequence';
is (1..Inf).map(* * 3) ~~ /12/, "12", 'an endless map';
is (gather { take "q"; take "zz"; die "too far" }).lazy ~~ /z/, "z", 'a gather stops at the match';

# A match in a block is seen after the block.
sub in-block   { { "xay" ~~ /(a)/ }; "$/$0" }
sub in-blocks  { { { "xay" ~~ /(a)/ } }; "$/$0" }
sub in-do      { do { { "xay" ~~ /$<n>=a/ }; ~$<n> } }
sub in-loop    { for 1 { { "xay" ~~ /a/ } }; ~$/ }
sub own        { { my $/ = 3; }; $/.defined }
sub after-fail { "k" ~~ /k/; { "k" ~~ /q/ }; $/.defined }
is in-block, "aa", 'a block';
is in-blocks, "aa", 'a block in a block';
is in-do, "a", 'a block in a do block';
is in-loop, "a", 'a block in a loop';
nok own, 'a $/ the block declares is its own';
nok after-fail, 'a failed match is seen too';

# $/ holds the list of a :g match as one item.
"abcabc" ~~ m:g/a/;
my $runs = 0;
$runs++ for $/;
is $runs, 1, 'for $/ runs once';
is $/.elems, 2, '$/.elems';
is @$/.map(*.from), (0, 3), '@$/';
$runs = 0;
$runs++ for "abcabc" ~~ m:g/a/;
is $runs, 2, 'what ~~ answers is a list';

# A capture whose name is no identifier.
grammar GB { token a { b } }
like ("abc" ~~ /<GB::a>/).raku, / '"GB::a" => Match.new' /, '.raku of <GB::a>';
