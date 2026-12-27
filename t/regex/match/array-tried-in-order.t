use v6;
use Test;

# An interpolated array is one group: what follows it is matched after
# whichever element is taken.

plan 9;

my @a = <a ab abc>;

is ("abcd" ~~ /||@a d/), "abcd", "elements tried in order, the rest of the regex after them";
is ("abcd" ~~ /|| @a d/), "abcd", "with a space after the bar";
is ("abcd" ~~ /|@a d/), "abcd", "the longest element first";
is ("abcd" ~~ /||@a/), "a", "the first element that matches";
is ("abcd" ~~ /|@a/), "abc", "the longest element that matches";
is ("abcd" ~~ /(||@a) d/)[0], "abc", "inside a capture";
is ("abcd" ~~ /x || @a d/), "abcd", "as one branch of several";
nok "abd" ~~ /^ x | @a z/, "no element followed by the rest";
is ("ababd" ~~ /@a+ d/), "ababd", "a quantifier counts whole elements";
