use v6.c;
use Test;

# In 6.c a contextualizer that holds nothing reads `$/` (#24983).

plan 9;

"abc" ~~ /(b)$<x>=c/;
is $(), 'bc', '$() is the text of the match';
is "$()", 'bc', 'in a string too';
is @().elems, 1, '@() are the positional captures';
is @()[0], 'b', 'the first of them';
is %()<x>, 'c', '%() are the named captures';
is $( ).elems, 0, 'with a space it is the empty list';
grammar G { token TOP { a { make 7 } } }
G.parse("a");
is $(), 7, '$() is what the match made';
"a" ~~ /a/;
$_ = 5;
is $(), 'a', 'and not the topic';
is $(3), 3, 'one with contents is unchanged';
