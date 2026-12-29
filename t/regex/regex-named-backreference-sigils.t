use Test;

plan 11;

nok 'a' ~~ / @<x> /, 'a reference to an absent capture fails to match';
ok 'aa' ~~ / ^ $<x>=a @<x> $ /, 'array sigil reads a scalar alias';
ok 'aa' ~~ / ^ @<x>=a @<x> $ /, 'array sigil reads an array alias';
nok 'ab' ~~ / ^ @<x>=a @<x> $ /, 'the captured text must match';
ok 'aaa' ~~ / ^ $<x>=a @<x>+ $ /, 'a quantified reference';
ok 'abab' ~~ / ^ @<x>=a @<x>=b @<x> $ /, 'adjacent captures form one span';
nok 'abb' ~~ / ^ @<x>=a @<x>=b @<x> $ /, 'the last entry alone is insufficient';
ok 'abab' ~~ / ^ $<x>=a $<x>=b $<x> $ /, 'scalar spelling reads the same span';
ok 'abab' ~~ / ^ @<x>=a @<x>=b [ @<x> ] $ /, 'an inline group reads the enclosing span';
ok 'acbb' ~~ / ^ @<x>=[a] [c] @<x>=b @<x> $ /, 'an intervening gap starts a new span';
ok 'acdbdb' ~~ / ^ @<x>=[a] [c] @<x>=d @<x>=b @<x> $ /, 'only the final run repeats';
