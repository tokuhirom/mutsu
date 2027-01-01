use Test;

# A `token` or `rule` hands out one match. `.parse` does not go back into the
# start rule for another one when the first stops short of the end.

plan 17;

my grammar Call { rule TOP { <x> }; regex x { a*? } }
nok Call.parse("a"), 'rule: a frugal call at the end';
is Call.subparse("a").pos, 0, '... takes nothing in a subparse';

my grammar Rule { rule TOP { a*? } }
nok Rule.parse("a"), 'rule: a frugal quantifier';
my grammar Token { token TOP { :i a*? } }
nok Token.parse("a"), 'token, with an adverb in the body';
my grammar Regex { regex TOP { a*? } }
ok Regex.parse("a"), 'regex: goes on to the end';
my grammar Ratcheted { regex TOP { :r a*? } }
nok Ratcheted.parse("a"), 'regex with :r: commits';
my grammar Loose { token TOP { :!r a*? } }
ok Loose.parse("a"), 'token with :!r: goes on to the end';
my grammar Anchored { token TOP { ^ a*? $ } }
ok Anchored.parse("aa"), 'an anchor in the token itself asks for more';
my grammar Proto { proto token TOP {*}; token TOP:sym<a> { a*? } }
nok Proto.parse("a"), 'a candidate of a proto';
my grammar Param { token TOP($x) { a*? } }
nok Param.parse("a", :args(\(1))), 'a token with a parameter';
nok Call.parse("a", :rule<TOP>), ':rule';
my grammar Alternation { token TOP { a || ab } }
nok Alternation.parse("ab"), '|| does not try a later branch';

my @ran;
my class Actions { method TOP($/) { @ran.push: ~$/ } }
my grammar Acted { token TOP { a .*? } }
nok Acted.parse("abc", :actions(Actions)), 'a parse with actions';
is @ran.join("|"), "a", '... runs the action once, for that match';

my grammar Callee { token TOP { <x> ab }; token x { :!r a* } }
nok Callee.parse("aab"), 'a token TOP ratchets a call';
my grammar Back { regex TOP { <x> ab }; token x { :!r a* } }
ok Back.parse("aab"), 'a callee with :!r gives back';
my grammar Kept { regex TOP { <x> ab }; regex x { :r a* } }
nok Kept.parse("aab"), 'a callee with :r does not';
