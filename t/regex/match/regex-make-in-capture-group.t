use Test;

# A `make` inside a capture group lands on that group's own Match, not on the
# enclosing one; and `.match` / `Regex.ACCEPTS` answer the top level's own
# `make` as `~~` does (#21388, Uni63).

plan 14;

"ab" ~~ /(a { make 1 })/;
is $0.made, 1, 'a positional group\'s make is its own .made';
is-deeply $/.made, Nil, 'it does not reach the enclosing match';
"ab" ~~ /(a { make ~$/ })b/;
is $0.made, 'a', '$/ inside the group is the group\'s match';
"aab" ~~ /[(a { make "x" })]+/;
is-deeply $0>>.made, [<x x>], 'each repetition keeps its own .made';
"ab" ~~ /$<n>=(a { make 5 })/;
is $<n>.made, 5, 'an aliased group too';
is-deeply $/.made, Nil, 'which does not reach the enclosing match either';
"ab" ~~ /(a { make 1 }) b { make 9 }/;
is $/.made, 9, 'the enclosing match keeps its own make';
is $0.made, 1, 'beside the group\'s';
"ab" ~~ /((a) { make $0 ~ "!" })/;
is $0.made, 'a!', 'a nested group\'s $0 inside the outer group';

is "a".match(/a { make 3 }/).made, 3, '.match answers the top level\'s make';
is /a { make 3 }/.ACCEPTS("a").made, 3, 'so does Regex.ACCEPTS';
"a" ~~ /a { make 7 }/;
is-deeply "b".match(/b/).made, Nil, 'an earlier match\'s make does not leak into .match';

my $enc = /^[ (<[a..z]>+ { make ~$/ }) || (. { make "<{~$/}>" }) ]* $ { make $0>>.made.join }/;
is $enc.ACCEPTS("q1r").made, 'q<1>r', 'the Uni63 shape: groups made, joined at the top';
sub enc { .ACCEPTS($^s).made given $enc }
is enc("ab2"), 'ab<2>', 'through given and a placeholder';
