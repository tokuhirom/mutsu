use v6;
use Test;

# #24491: `.grabpairs` without a count on an empty BagHash or MixHash.

plan 3;

ok BagHash.new.grabpairs =:= Nil, 'BagHash';
ok MixHash.new.grabpairs =:= Nil, 'MixHash';
is-deeply (my $b = BagHash.new('a', 'a')).grabpairs, (a => 2), 'one that holds a pair';
