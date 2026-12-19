use v6;
use MONKEY-TYPING;
use Test;

# #22737: `augment grammar` parses and adds tokens, rules and regexes to an
# existing grammar; redeclaring a regex the grammar already has is refused,
# as in rakudo.

plan 6;

grammar G { token TOP { "x" } }

augment grammar G {
    token later { "z" }
    rule two { "a" "b" }
    regex any { . }
}

is ~G.parse("z", :rule<later>), "z", 'augmented token';
is ~G.parse("x"), "x", 'original TOP still parses';
ok G.^find_method("later").defined, 'augmented token is a method';
is ~G.parse("a b", :rule<two>), "a b", 'augmented rule';
is ~G.parse("q", :rule<any>), "q", 'augmented regex';

throws-like q[use MONKEY-TYPING; grammar H { token TOP { x } }; augment grammar H { token TOP { y } }],
    Exception,
    message => /"Package 'H' already has a regex 'TOP'"/,
    'redeclaring an existing token in an augment dies';
