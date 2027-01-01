use Test;

# `$0` fails where its group did not take part in the match. An empty text is
# what a group that matched nothing has.

plan 18;

nok 'ab' ~~ / (x)? $0 b /, 'a group with `?`';
nok 'ab' ~~ / (x)?? $0 b /, '... with `??`';
nok 'ab' ~~ / (x)* $0 b /, '... with `*`';
nok 'ab' ~~ / (x)** 0..1 $0 b /, '... with `** 0..1`';
nok 'ab' ~~ / [ (x) || a ] $0 b /, 'a group of a branch that was not taken';
nok 'ab' ~~ / [ a || (x) ] $0 b /, '... of one that was not tried';
nok 'ab' ~~ / ((x)? $0) b /, 'a group in a group';
nok 'ab' ~~ / (x)? {} $0 b /, 'after a block';
nok 'xb' ~~ / (x)? $0 b /, 'giving the group up does not help';

is 'xxb' ~~ / (x)? $0 b /, 'xxb', 'the group that matched is compared';
is 'axxb' ~~ / (x)* $0 b /, 'xxb', '... also when that takes a shorter match';
is 'ab' ~~ / (<?>)? $0 b /, 'b', 'a group that matched nothing is the empty text';
is 'ab' ~~ / (x*) $0 b /, 'b', '... with the quantifier inside it too';
is 'ab' ~~ / (x)? $0? b /, 'b', 'a backreference can be optional';
is 'ab' ~~ / (x)? <!before $0> b /, 'b', '... or be looked for in vain';
is 'ab' ~~ / $<x>=[x]* $<x> b /, 'b', 'a named group of no iterations is the empty text';
nok 'abcabc' ~~ m:c(0)/ (<[abc]>)?? $0 /, 'no two equal characters, no match';
is 'abccb' ~~ / (<[abc]>)?? $0 b /, 'ccb', '... and compared then';
