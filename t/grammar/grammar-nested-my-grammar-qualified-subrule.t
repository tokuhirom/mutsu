use Test;
use lib 't/lib';

# A rule that calls a rule of a `my grammar` nested in the same body
# (`<.In::t>`) still finds it once the body's scope is gone: from `.parse`,
# and from a unit that imported the rule (#21471, US-ASCII's `:ABNF` tokens).
# Expected answers are rakudo 2026.11's.

plan 5;

grammar NG {
    my grammar In { token t { a } }
    token T { <.In::t> }
    token U { <In::t> b }
}

is ~NG.parse('a', :rule<T>), 'a', '.parse runs a rule calling a nested my grammar';
nok NG.parse('b', :rule<T>), '... and it is that grammar\'s rule';
is ~NG.parse('ab', :rule<U>)<In::t>, 'a', 'a capturing call captures under the written name';

{
    use NestedMyGrammarExport;
    ok so 'a' ~~ /<Q>/, 'an imported rule calling a nested my grammar matches';
    nok so 'b' ~~ /<Q>/, '... only what that rule matches';
}
