use Test;

# `[andthen]` and its relatives hand each element on as the topic, as the
# operators written out do (#24992).

plan 10;

is ([andthen] 42, $_ + 1), 43, 'the topic is the element before';
is ([andthen] 5, $_ + 1, $_ * 2), 12, 'and moves along';
is ([andthen] 1, { 5 }), 5, 'a block is called';
is ([andthen] 1, -> $x { $x + 1 }), 2, 'with the element before';
is-deeply ([andthen] Int, 5), Empty, 'an undefined element ends in Empty';
is ([orelse] Int, { 7 }), 7, '[orelse] calls a block';
is ([orelse] Any, Int, 3, 4), 3, '[orelse] answers the first defined element';
is ([notandthen] Int, $_.^name), 'Int', '[notandthen] sets the topic';
my $calls = 0;
my $e = ([andthen] Int, $calls++);
is $calls, 0, 'what follows an undefined element does not run';
is ([andthen] 9), 9, 'one element is the answer';
