use Test;

plan 4;

# `<name regex>` calls the rule with the regex as its argument (#22991).
my regex r($x) { a }
is ~("ab" ~~ / <r a> /), 'a', '<r a> calls r';
is ~("ab" ~~ / <x=r a> /)<x>, 'a', 'an alias of the call';

my regex t($x) { <$x> }
is ~("ab" ~~ / <t b> /), 'b', 'the argument is a regex the rule can use';

grammar G { token TOP { <w a> }; token w($x) { <$x> } }
ok G.parse("a"), 'inside a grammar';
