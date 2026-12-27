use v6;
use Test;

# `<.name>`, `<alias=.name>` and an item of a character class (`<+name>`) are
# method calls on the cursor: a lexical `my token name` is not a method.

plan 18;

my token num { \d }
my token alpha { \d }

ok "3" ~~ /<num>/, '<num> finds the lexical token';
ok "3" ~~ /<.&num>/, '<.&num> does too';

throws-like { "3" ~~ /<.num>/ }, X::Method::NotFound, '<.num> does not';
throws-like { "3" ~~ /<z=.num>/ }, X::Method::NotFound, '<z=.num> does not';
throws-like { "3" ~~ /<+num>/ }, X::Method::NotFound, '<+num> does not';
throws-like { "3" ~~ /<-num>/ }, X::Method::NotFound, '<-num> does not';
throws-like { "3" ~~ /<[a] + num>/ }, X::Method::NotFound, '<[a] + num> does not';

nok "3" ~~ /<+alpha>/, '<+alpha> is the built-in class';
ok "a" ~~ /<+alpha>/, '... which matches a letter';
is ~("a3" ~~ /<-alpha>/), "3", '<-alpha> negates the built-in';

class C {
    token num { \d }
    method m { "3" ~~ /<.num>/ }
}
throws-like { C.m }, X::Method::NotFound, 'nor does a pattern in a class: its cursor is a Match';

grammar Parent { token digit3 { 3 } }
grammar Child is Parent { token TOP { <+digit3 +[a]>+ } }
is ~Child.parse("3a"), "3a", 'an inherited token too';

# An unknown name dies when it is called, each time.
for 1..2 -> $n {
    throws-like { "3" ~~ /<+nosuch>/ }, X::Method::NotFound, "<+nosuch> dies, run $n";
    throws-like { "3" ~~ /<-nosuch>/ }, X::Method::NotFound, "<-nosuch> dies, run $n";
}
is ~("3" ~~ /<[3] + nosuch>/), "3", 'an earlier part that matches comes first';
grammar P { token TOP { <[a] + n>+ }; proto token n {*} }
ok P.parse("a"), 'a proto without candidates is a known name';
